#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w289-g09 triad (INV-QUAL-007): ghcd --lsp/--dap/--mcp
session-state isolation + malformed-request fail-closed handling.
Regression: stepBack rewound every thread (global journal), genInputs
with negative arity hung, LSP served requests after shutdown and
truncated float positions to ints. Positive (+): initialize-once,
bounded journal with per-thread step-back, normal parse/decode/gen.
Negative (-): deep/duplicate-key JSON, float position, oversized
didOpen, missing didOpen text, oversized evaluate/header/expr and
whitespace tool text all refuse with state unchanged."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists", "-threaded", "-hide-all-packages", "-package", "base",
         "-package", "containers", "-package", "bytestring"]
PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures -Wno-x-partial #-}
module Main (main) where
import Data.List (isInfixOf)
import qualified Data.ByteString as B
import System.Exit (exitFailure)
import LspServer (handleJson, newServer)
import GhcdDapEngine
import GhcdMcpCore
req :: Int -> String -> String -> String
req i m p = "{\"jsonrpc\":\"2.0\",\"id\":" ++ show i ++ ",\"method\":\"" ++ m ++ "\",\"params\":" ++ p ++ "}"
srv0 = newServer "module M where\nfoo :: Int\nfoo = 1\nbar = foo\n" [] [] [] []
(srvI, rI) = handleJson srv0 (req 1 "initialize" "{}")
(_srvBad, rBad2) = handleJson srvI (req 2 "initialize" "{}")
(srvH, rH) = handleJson srvI (req 3 "textDocument/hover" "{\"file\":1,\"line\":3,\"col\":0}")
(srvS, rS) = handleJson srvH (req 4 "shutdown" "{}")
(srvA, rA) = handleJson srvS (req 5 "textDocument/hover" "{\"file\":1,\"line\":3,\"col\":0}")
(_srvE, rE) = handleJson srvA "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}"
(srvDeep, rDeep) = handleJson srv0 (replicate 500 '[' ++ replicate 500 ']')
(srvDup, rDup) = handleJson srv0 "{\"jsonrpc\":\"2.0\",\"id\":7,\"id\":8,\"method\":\"initialize\",\"params\":{}}"
(_sF, rFloat) = handleJson srv0 (req 9 "textDocument/hover" "{\"file\":1,\"line\":1.5,\"col\":0}")
bigOpen = req 1 "textDocument/didOpen" ("{\"textDocument\":{\"uri\":\"file:///b.hs\",\"text\":\"" ++ replicate 8388609 'x' ++ "\"}}")
(srvBig, rBig) = handleJson srv0 bigOpen
(srvNoTxt, rNoTxt) = handleJson srv0 (req 1 "textDocument/didOpen" "{\"textDocument\":{\"uri\":\"file:///b.hs\"}}")
fib1 = ModelFiber "fib-1" Unmasked Nothing [DapFrame "main" ActiveFrame "M.main" 9 20 (Just "strictAdd")] [] []
fib2 = ModelFiber "fib-2" Unmasked Nothing [DapFrame "g" ActiveFrame "M.g" 1 5 Nothing] [] []
fib2b = ModelFiber "fib-2" Unmasked Nothing [DapFrame "g" ActiveFrame "M.g" 3 5 Nothing] [] []
sess0 = addThread (addThread emptySession 2 fib2) 1 fib1
(sess1, _rNext) = dispatch sess0 (ReqNext 1)
sess2 = addThread sess1 2 fib2b
(sess3, _rBack) = dispatch sess2 ReqStepBack
framesOf s t = fmap fiberFrames (lookup t (sessThreads s))
fibJ = ModelFiber "j" Unmasked Nothing [DapFrame "m" ActiveFrame "M.m" 1 100000 Nothing] [] []
sessJ = addThread emptySession 1 fibJ
sessCap = foldl (\s _ -> fst (dispatch s (ReqNext 1))) sessJ ([1..1100] :: [Int])
hdrBig = B.pack (replicate 70000 120 ++ [13,10,13,10,123,125])
nestExpr :: Int -> String
nestExpr n = if n == 0 then "x" else "(f " ++ nestExpr (n - 1) ++ ")"
legs =
  [ ("regression/deep-json-refused", "-32700" `isInfixOf` head rDeep && srvDeep == srv0)
  , ("regression/duplicate-key-refused", "-32700" `isInfixOf` head rDup && srvDup == srv0)
  , ("regression/stepback-per-thread", framesOf sess3 1 == Just (fiberFrames fib1) && framesOf sess3 2 == Just (fiberFrames fib2b))
  , ("positive/initialize-once", "capabilities" `isInfixOf` head rI)
  , ("positive/hover-before-shutdown", not ("-326" `isInfixOf` head rH))
  , ("positive/shutdown-ack", "\"result\":null" `isInfixOf` head rS)
  , ("positive/exit-silent", rE == [])
  , ("positive/journal-capped", length (sessJournal sessCap) == 1024)
  , ("positive/frame-roundtrip", decodeFrame (encodeFrame (B.pack [123,125])) == Right (B.pack [123,125]))
  , ("positive/parseExpr-normal", parseExpr "(+ x 1)" == Right (Add (Var "x") (Lit 1)))
  , ("positive/genInputs-normal", genInputs 42 2 2 == genInputs 42 2 2 && map length (genInputs 42 2 3) == [2,2,2])
  , ("negative/second-initialize-refused", "-32600" `isInfixOf` head rBad2 && "already initialized" `isInfixOf` head rBad2)
  , ("negative/after-shutdown-refused", "-32600" `isInfixOf` head rA && "server shut down" `isInfixOf` head rA && srvA == srvS)
  , ("negative/float-position-refused", "-32602" `isInfixOf` head rFloat)
  , ("negative/oversized-didOpen-refused", "document too large" `isInfixOf` concat rBig && srvBig == srv0)
  , ("negative/missing-text-didOpen-refused", "-32602" `isInfixOf` concat rNoTxt && srvNoTxt == srv0)
  , ("negative/evaluate-oversized-refused", dispatch livePausedSession (ReqEvaluate 1 (replicate 2000 'x') False) == (livePausedSession, RespError "bad evaluate expression: too long (max 1024)"))
  , ("negative/header-oversized-refused", case decodeFrame hdrBig of Left m -> "header too large" `isInfixOf` m; Right _ -> False)
  , ("negative/parseExpr-too-deep-refused", case parseExpr (nestExpr (400 :: Int)) of Left m -> "too deep" `isInfixOf` m; Right _ -> False)
  , ("negative/whitespace-tool-text-refused", checkToolText "symbol" "   " == Left "symbol: missing or empty parameter")
  , ("negative/genInputs-arity-clamped", genInputs 42 (-3) 3 == [[],[],[]] && genInputs 42 2 (-1) == [])
  ]
main = do
  mapM_ (\(n, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ n)) legs
  if all snd legs then return () else exitFailure
'''
class W289GhcdLspDapMcpTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which("ghc")
        if cls.ghc is None: raise unittest.SkipTest("ghc not on PATH")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289g09-"); td = Path(cls.tmp.name)
        (td / "Probe.hs").write_text(PROBE, encoding="utf-8")
        extra = [] if sys.platform == "darwin" else ["-optl-lcrypto"]
        cmd = [cls.ghc, "--make", *FLAGS, *extra, "-inative-hs/ghcd", "-inative-hs/codegen",
               "-outputdir", str(td / "obj"), "-o", str(td / "probe"), str(td / "Probe.hs")]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        if proc.returncode != 0: raise AssertionError("probe build failed:\n" + proc.stderr[-4000:])
        cls.out = subprocess.run([str(td / "probe")], capture_output=True, text=True, timeout=120)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_probe_legs(self) -> None:
        legs = ("regression/deep-json-refused", "regression/duplicate-key-refused", "regression/stepback-per-thread",
                "positive/initialize-once", "positive/hover-before-shutdown", "positive/shutdown-ack", "positive/exit-silent",
                "positive/journal-capped", "positive/frame-roundtrip", "positive/parseExpr-normal", "positive/genInputs-normal",
                "negative/second-initialize-refused", "negative/after-shutdown-refused", "negative/float-position-refused",
                "negative/oversized-didOpen-refused", "negative/missing-text-didOpen-refused",
                "negative/evaluate-oversized-refused", "negative/header-oversized-refused",
                "negative/parseExpr-too-deep-refused", "negative/whitespace-tool-text-refused", "negative/genInputs-arity-clamped")
        for leg in legs:
            with self.subTest(leg=leg): self.assertIn("PASS " + leg, self.out.stdout, self.out.stdout + self.out.stderr)
        self.assertNotIn("FAIL ", self.out.stdout)
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    def test_hygiene_and_java_leg(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        src = Path(self.tmp.name) / "GateSmoke.java"
        src.write_text("public final class GateSmoke { public static boolean initialized(boolean i) { return i; } }\n")
        try: out = cached_javac([src], release="17")
        except FileNotFoundError: self.skipTest("javac not available")
        self.assertTrue((out / "GateSmoke.class").is_file())
if __name__ == "__main__": unittest.main()
