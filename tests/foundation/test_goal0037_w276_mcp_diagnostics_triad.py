#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s5c INV-QUAL-007 triad: exe:ghc --mcp live diagnostics.
In-process typecheck diagnostics (mcpDiagnostics[Of]) over a resident
epoch, daemon-epoch-bound variant (mcpDiagnosticsBound, INV-COMP-008),
stale/unknown refusal via GhcdMcpJsonRpc ghcd.diagnostics, no spawns.
Regression: lookupEpoch collapsed stale/unknown into "unknown epoch";
now requireEpochForTool distinguishes them, RPC refuses epoch<0 and
non-string daemon_epoch. (+): GHC-00005 arity for badAdd via direct,
bound, and RPC legs; disk writes 0. (-): unbound/malformed/drifted
fingerprint, stale/unknown epoch, epoch=-1, missing, numeric fp.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"
BIN = ROOT / ".build/w276-s5c/mcp-diag-harness"
FP, FP2 = "a" * 64, "b" * 64
HARNESS = r'''
module Main (main) where
import Control.Concurrent.MVar (MVar)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import GhcDiagnosticsJson (Diagnostic (..), diagCodeText)
import GhcdMcpEpoch (EpochId, EpochStore, SpeculateError, TextEdit (..),
  WorkspaceFile (..), advanceClock, baseEpoch, bindStoreFingerprint, newStore, storeDiskWrites)
import GhcdMcpJsonRpc (RpcEnv (..), dispatch)
import GhcdMcpTools (defaultRunProps, mcpDiagnostics, mcpDiagnosticsBound,
  parseWorkspaceFile, speculateTool)
lines0 :: [String]
lines0 = ["module Main", "sig inc :: Int -> Int", "def inc x = (+ x 1)",
  "sig badAdd :: Int -> Int", "def badAdd x y = (+ x y)"]
mkStore :: IO (MVar EpochStore)
mkStore = do
  st <- newStore
  let wf = WorkspaceFile "F" lines0
      m0 = Map.fromList (parseWorkspaceFile wf Map.empty)
  _ <- baseEpoch st [("F", lines0)] (Map.toList m0)
  pure st
tag :: String -> Either String [Diagnostic] -> IO ()
tag k (Left e) = putStrLn (k ++ " Left " ++ e)
tag k (Right ds) = putStrLn (k ++ " Right n=" ++ show (length ds) ++ " "
  ++ unwords [diagCodeText (diagCode d) ++ ":" ++ diagMessage d | d <- ds])
eidOf :: Either SpeculateError (EpochId, [a]) -> EpochId
eidOf (Right (e, _vs)) = e
eidOf (Left _err) = 0
main :: IO ()
main = do
  st <- mkStore
  tag "direct" =<< mcpDiagnostics st 0 Nothing
  tag "unbound" =<< mcpDiagnosticsBound st (replicate 64 'a') 0 Nothing
  ok <- bindStoreFingerprint st (replicate 64 'a')
  putStrLn ("bind " ++ show ok)
  tag "boundok" =<< mcpDiagnosticsBound st (replicate 64 'a') 0 Nothing
  tag "drift" =<< mcpDiagnosticsBound st (replicate 64 'b') 0 Nothing
  tag "malformed" =<< mcpDiagnosticsBound st "nope" 0 Nothing
  tag "unknown-d" =<< mcpDiagnostics st 9999 Nothing
  r1 <- speculateTool st 0 [TextEdit "F" 3 3 ["def inc x = (+ x 9)"]] defaultRunProps
  advanceClock st 700
  r2 <- speculateTool st 0 [TextEdit "F" 3 3 ["def inc x = (+ x 10)"]] defaultRunProps
  putStrLn ("eids " ++ show (eidOf r1) ++ " " ++ show (eidOf r2))
  tag "stale" =<< mcpDiagnostics st (eidOf r1) Nothing
  w <- storeDiskWrites st
  putStrLn ("disk " ++ show w)
  let env = RpcEnv st
      call i p = dispatch env ("{\"jsonrpc\":\"2.0\",\"id\":" ++ show (i :: Int)
        ++ ",\"method\":\"ghcd.diagnostics\",\"params\":" ++ p ++ "}")
      showR k (Just s) | "GHC-00005" `isInfixOf` s = putStrLn (k ++ " ok-arity")
        | otherwise = putStrLn (k ++ " " ++ s)
      showR k Nothing = putStrLn (k ++ " Nothing")
  showR "rpc-ok" =<< call 1 "{\"epoch\":0}"
  showR "rpc-bound" =<< call 2 ("{\"epoch\":0,\"daemon_epoch\":\"" ++ replicate 64 'a' ++ "\"}")
  showR "rpc-drift" =<< call 3 ("{\"epoch\":0,\"daemon_epoch\":\"" ++ replicate 64 'b' ++ "\"}")
  showR "rpc-badfp" =<< call 4 "{\"epoch\":0,\"daemon_epoch\":7}"
  showR "rpc-neg" =<< call 5 "{\"epoch\":-1}"
  showR "rpc-missing" =<< call 6 "{}"
  showR "rpc-stale" =<< call 7 ("{\"epoch\":" ++ show (eidOf r1) ++ "}")
'''
def run(cmd, cwd, timeout=900):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def build_harness(work: Path) -> Path:
    ghc = os.environ.get("GHC") or shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [GHCD / n for n in ("GhcdMcpTools.hs", "GhcdMcpJsonRpc.hs", "GhcdMcpEpoch.hs")] + [Path(__file__)]
    owned += [GHCD / n for n in ("GhcdMcpHs.hs", "GhcdMcpCore.hs", "GhcDiagnosticsJson.hs")]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True)
    harness = work / "Harness.hs"; harness.write_text(HARNESS, encoding="utf-8")
    flags = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
             "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
             "-Wmissing-export-lists", "-hide-all-packages", "-package", "base", "-package", "bytestring",
             "-package", "containers", "-package", "unix", "-package", "ghc", "-package", "ghc-boot",
             f"-i{GHCD}", f"-i{ROOT / 'native-hs/codegen'}", f"-i{ROOT / 'native-hs/declscc'}"]
    proc = run([ghc, "--make", *flags, "-outputdir", str(BIN.parent / "obj"), "-o", str(BIN), str(harness)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
def code_text(p: Path) -> str:
    return "\n".join(l for l in p.read_text(encoding="utf-8").splitlines() if not l.strip().startswith("--"))
class McpDiagnosticsTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w276s5c-")
        cls.work = Path(cls.tmp.name); cls.bin = build_harness(cls.work)
        proc = run([str(cls.bin)], cls.work, 300)
        assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict((l.split(" ", 1) + [""])[:2] for l in proc.stdout.splitlines())
        cls.raw = proc.stdout
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_stale_distinct_from_unknown(self) -> None:
        self.assertIn("stale epoch 1", self.out["stale"])
        self.assertIn("unknown epoch 9999", self.out["unknown-d"])
        self.assertIn("stale epoch 1", self.out["rpc-stale"])
        self.assertIn("-32000", self.out["rpc-stale"])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_direct_bound_rpc(self) -> None:
        for k in ("direct", "boundok"):
            self.assertIn("Right n=1 GHC-00005:arity mismatch for badAdd", self.out[k], k)
        self.assertEqual(self.out["bind"], "True")
        self.assertEqual(self.out["rpc-ok"], "ok-arity")
        self.assertEqual(self.out["rpc-bound"], "ok-arity")
        self.assertEqual(self.out["disk"], "0")
    def test_3_negative_epoch_and_fingerprint_refusals(self) -> None:
        self.assertIn("unbound epoch store", self.out["unbound"])
        self.assertIn("daemon epoch mismatch", self.out["drift"])
        self.assertIn("malformed fingerprint", self.out["malformed"])
        self.assertIn("-32000", self.out["rpc-drift"]); self.assertIn("mismatch", self.out["rpc-drift"])
        for k in ("rpc-badfp", "rpc-neg", "rpc-missing"):
            self.assertIn("-32602", self.out[k], k)
    def test_4_static_no_subprocess_and_wiring(self) -> None:
        tools = (GHCD / "GhcdMcpTools.hs").read_text(encoding="utf-8")
        rpc = (GHCD / "GhcdMcpJsonRpc.hs").read_text(encoding="utf-8")
        for tok in ("mcpDiagnosticsBound", "mcpDiagnosticsOf", "requireEpochForTool",
                    "validateEpochTokenBoundIO", "Note [W276 MCP in-process diagnostics"):
            self.assertIn(tok, tools)
        self.assertIn("mcpDiagnosticsBound (rpcStore env)", rpc)
        self.assertIn("daemon_epoch", rpc)
        for name, src in (("GhcdMcpTools.hs", tools), ("GhcdMcpJsonRpc.hs", rpc)):
            for bad in ("System.Process", "rawSystem", "createProcess", "callProcess", "readProcess"):
                self.assertNotIn(bad, code_text(GHCD / name), name + ":" + bad)
if __name__ == "__main__": unittest.main()
