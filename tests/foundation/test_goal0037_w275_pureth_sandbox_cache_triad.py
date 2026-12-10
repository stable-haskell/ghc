#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w275-s8c PureTH BCOv2 sandbox + CAS cache.

Regression: primops inside ``MTmcLoop`` bodies were invisible to
``usedPrimops`` (dynamic gate bypass), ``LetS`` declaration bodies did
not count toward ``expDepth``, qualified names could be sliced out of
the reification env (stale CAS hit), blank epoch fingerprints passed
``mkEpoch``, and host-IO names (``unsafeFixIO``, ``IORef`` family,
``throwIO``, ``forkIO``, ``getHostName``, ``rawSystem``) passed the gate.
Positive: pure ``2+3`` still evaluates in-process; epoch keys hit.
Negative: every gap above now fails closed (refusal, miss, or Left).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
GATE = (MSTG / "PureThImpurityGate.hs").read_text()
PROBE = r'''
module Main (main) where
import Data.List (isInfixOf)
import MstgAst
import PureThAst
import PureThImpurityGate
import PureThBcoV2Eval
import PureThCasCache
import PureThReify
must :: String -> Bool -> IO ()
must label ok = if ok then pure () else ioError (userError ("FAIL: " ++ label))
n1, n2 :: Exp
n1 = LitE (IntegerL 2); n2 = LitE (IntegerL 3)
plusE :: Exp
plusE = InfixE (Just n1) (VarE (mkNameQ Nothing "+")) (Just n2)
ident :: MstgIdent
ident = MstgIdent Nothing Nothing "" "x" Nothing Nothing
binder :: MstgBinder
binder = MstgBinder ident [] Nothing
loopBody :: MstgExpr
loopBody = MTmcLoop binder (MLitArg (NumberLit "int" "0"))
  (MOp (MPrimOp "readWord8OffAddr#") [] [] Nothing) ident ident ident
loopMod :: MstgModule
loopMod = MstgModule "u" "M" "jvm-unknown-java25-ghc" "2.3" [] [] [] [] []
  [MBindGroup False [MstgBind binder (MClosure "reentrant" "current" [] [] loopBody Nothing Nothing)]]
deep :: Exp
deep = foldr (const ParensE) (LitE (IntegerL 1)) [1 :: Int .. 6]
letSDeep :: Exp
letSDeep = DoE [LetS [ValD (VarP (mkNameQ Nothing "x")) (NormalB deep) []]]
env1 :: ReifyEnv
env1 = emptyReifyEnv { envVars = [(mkNameQ Nothing "answer", VarEntry StarT Nothing)] }
goodKey :: CasKey
goodKey = CasKey (replicate 64 'a') (replicate 64 'b')
entry1 :: CasEntry
entry1 = CasEntry 42 "jvm-unknown-java25-ghc"
main :: IO ()
main = do
  must "pure eval" (evalSpliceInt defaultEvalConfig plusE == Right 5)
  must "pure gate clean" (gatePassed (checkExp (1, 1) plusE))
  let bad = [("System.IO.Unsafe", "unsafeFixIO"), ("Data.IORef", "readIORef")
            , ("Data.IORef", "atomicModifyIORef'"), ("Control.Exception", "throwIO")
            , ("Control.Concurrent", "forkIO"), ("Network.Socket", "getHostName")
            , ("System.Process", "rawSystem"), ("System.FilePath", "canonicalizePath")]
  must "host io refused" (all (\p -> not (gatePassed (checkExp (1, 1) (VarE (mkNameQ (Just (fst p)) (snd p)))))) bad)
  must "raw quasi refused" (not (gatePassed (checkExp (1, 1) (QuasiE "regex" "getHostName"))))
  must "tmc primop seen" ("readWord8OffAddr#" `elem` usedPrimops loopMod)
  must "tmc trace refused" (not (gatePassed (checkEvalTrace (1, 1) (usedPrimops loopMod))))
  must "lets depth" (expDepth letSDeep > 6)
  must "qualified slice kept" ("answer" `isInfixOf` renderEnv (sliceEnv (VarE (mkNameQ (Just "Mod") "answer")) env1))
  must "blank epoch refused" (case mkEpoch "  " "r" "c" of Left _ -> True; Right _ -> False)
  must "validKey" (validCasKey goodKey && not (validCasKey (CasKey "zz" "yy")))
  case cacheInsertChecked goodKey entry1 emptyCache of
    Left _ -> ioError (userError "FAIL: checked insert")
    Right c -> must "target lookup"
      (cacheLookupTarget "jvm-unknown-java25-ghc" goodKey c == Just entry1
        && cacheLookupTarget "wasm32-wasi-wasmgc-ghc" goodKey c == Nothing)
  must "bad insert refused" (case cacheInsertChecked (CasKey "x" "y") entry1 emptyCache of Left _ -> True; Right _ -> False)
'''
NEW_SYMS = ["unsafeFixIO", "readIORef", "writeIORef", "atomicModifyIORef'", "throwIO",
            "forkIO", "getHostName", "rawSystem", "spawnProcess", "removeFile",
            "canonicalizePath", "getTemporaryDirectory", "getArgs", "unsafeEquality#"]

class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("no ghc on PATH")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w275pureth-")
        src = Path(cls.tmp.name) / "Probe.hs"; src.write_text(PROBE)
        binp = Path(cls.tmp.name) / "probe"
        cmd = [ghc, "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
               "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
               "-hide-all-packages", "-package", "base", "-package", "containers",
               "-package", "bytestring", f"-i{MSTG}", f"-i{ROOT}/native-hs/codegen",
               f"-i{ROOT}/native-hs/jstg", str(src), "-outputdir", cls.tmp.name, "-o", str(binp)]
        if sys.platform.startswith("linux"):
            cmd.append("-optl-lcrypto")
        cls.buildres = subprocess.run(cmd, capture_output=True, text=True, timeout=600)
        cls.proberun = subprocess.run([str(binp)], capture_output=True, text=True, timeout=120) if cls.buildres.returncode == 0 else None

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def test_probe_green(self):
        self.assertEqual(self.buildres.returncode, 0, self.buildres.stdout + self.buildres.stderr)
        self.assertIsNotNone(self.proberun)
        self.assertEqual(self.proberun.returncode, 0, self.proberun.stdout + self.proberun.stderr)

    def test_gate_tables_mirror_new_syms(self):
        for s in NEW_SYMS:
            self.assertGreaterEqual(GATE.count('"' + s + '"'), 2, s)  # name + raw tables

    def test_cabal_strict_and_anchors(self):
        cabal = (MSTG / "pure-th.cabal").read_text()
        self.assertIn("-Wall -Werror", cabal)
        ev = (MSTG / "PureThBcoV2Eval.hs").read_text()
        self.assertIn("MTmcLoop _ _ body _ _ _ -> exprPrimsD body rest", ev)
        self.assertIn("LetS ds -> 1 + maxDepths (map decDepth ds)", ev)
        ca = (MSTG / "PureThCasCache.hs").read_text()
        for anchor in ("validCasKey", "cacheInsertChecked", "cacheLookupTarget", "BlankCompilerFingerprint"):
            self.assertIn(anchor, ca)

if __name__ == "__main__":
    unittest.main(verbosity=2)
