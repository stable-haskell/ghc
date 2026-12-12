#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w295-g02: DAP/MCP stepping gates, schema bounds, epoch invalidation.
Regression: DAP cond gates counted Chars not UTF-8 bytes, SymId digit fold
unbounded, provenance numbers wrapped Int, tools/call arguments skipped the
schema shapes, negative epoch tokens wrapped Word64, replacement budget
char-counted, huge literals parsed. Positive (+): byte/epoch boundaries hold.
Negative (-): overlong/multibyte/oversize/malformed refuse fail-closed."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build/w295-g02"; HBIN = BUILD / "harness"; HOBJ = BUILD / "hobj"
OWNED = [ROOT / f"native-hs/ghcd/{n}" for n in ("GhcdDapEngine.hs", "DapRuntimeGate.hs", "GhcdMcpCore.hs", "GhcdMcpTools.hs", "GhcdMcpJsonRpc.hs")]
HARNESS = r'''{-# OPTIONS_GHC -Wno-missing-signatures -Wno-type-defaults #-}
module Main (main) where
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import DapRuntimeGate (GateAction (..), gateDigest, newGate, runAction)
import GhcdDapEngine
import GhcdMcpCore (Expr (..), parseExpr)
import GhcdMcpEpoch (TextEdit (..), baseEpoch, newStore)
import GhcdMcpJson (jNum, jObj, jStr)
import GhcdMcpJsonRpc (symIdFromString)
import GhcdMcpTools (McpRpcError (..), checkMcpRequestEpoch, validateMcpRequest, validateSpeculateArgs)
import GhcdMcpTypes (symIdToString)
die m = hPutStrLn stderr m >> exitFailure; need c m = if c then pure () else die m
isOk r = case r of RespOk _ -> True; RespError _ -> False
isErrMsg m r = r == RespError m
em = '\8212'; e2 = '\233'
fr0 = case fiberFrames livePausedFiber of (f0 : _rest) -> f0; [] -> DapFrame "?" ActiveFrame "?" 1 1 Nothing
toolsCall args = jObj [("jsonrpc", jStr "2.0"), ("id", jNum 1), ("method", jStr "tools/call"), ("params", jObj [("name", jStr "ghcd.get_decl_slice"), ("arguments", jObj args)])]
reqEpoch n = jObj [("jsonrpc", jStr "2.0"), ("id", jNum 7), ("method", jStr "ghcd.diagnostics"), ("params", jObj [("epoch", jNum n)])]
rpcCodeMsg r = case r of Left e -> (mreCode e, mreMessage e); Right _ -> (0, "")
regChecks = do
  need (dispatch livePausedSession (ReqSetCondBp "F.hs" 1 (replicate 400 em) Nothing) == (livePausedSession, RespError "bad condition: condition too long")) "cond-bytes" >> putStrLn "REG-COND-BYTE-GATE"
  need (dispatch livePausedSession (ReqEvaluate 1 (replicate 400 em) False) == (livePausedSession, RespError "bad evaluate expression: too long (max 1024)")) "eval-bytes" >> putStrLn "REG-EVAL-BYTE-GATE"
  need (frameColumn (fr0 { frameProvenance = "M.f (F.hs:1:" ++ replicate 25 '9' ++ ")" }) == 1) "prov-wrap" >> putStrLn "REG-PROVENANCE-NO-WRAP"
  need (isLeft (validateMcpRequest (toolsCall [("depth", jNum 99)]))) "nested-depth" >> putStrLn "REG-TOOLSCALL-NESTED-DEPTH"
  store <- newStore; _ <- baseEpoch store [] []
  rNeg <- checkMcpRequestEpoch store (reqEpoch (-1))
  need (fst (rpcCodeMsg rNeg) == (-32000) && "out of range" `isInfixOf` snd (rpcCodeMsg rNeg)) "epoch-wrap" >> putStrLn "REG-EPOCH-NO-WRAP"
  need (isLeft (validateSpeculateArgs [TextEdit "F.hs" 1 1 [replicate 400000 em]])) "repl-bytes" >> putStrLn "REG-REPLACEMENT-BYTE-GATE"
  need (symIdFromString (replicate 60000 '9' ++ ".0.0.0") == Nothing) "sym-flood" >> putStrLn "REG-SYMID-DIGIT-CAP"
posChecks = do
  need (isOk (snd (dispatch livePausedSession (ReqSetCondBp "F.hs" 1 (replicate 512 e2) Nothing)))) "cond-512x2" >> putStrLn "POS-COND-BYTE-BOUNDARY"
  need (isOk (snd (dispatch livePausedSession (ReqSetBreakpoints (replicate 4096 'a') [1])))) "src-4096" >> putStrLn "POS-SOURCE-BOUNDARY"
  need (symIdFromString "18446744073709551615.4294967295.2.4294967295" /= Nothing && fmap symIdToString (symIdFromString "1.2.0.3") == Just "1.2.0.3") "sym-max" >> putStrLn "POS-SYMID-BOUNDARIES"
  need (frameColumn (fr0 { frameProvenance = "M.f (F.hs:3:7)" }) == 7 && frameSourcePath (fr0 { frameProvenance = "M.f (F.hs:3:7)" }) == "F.hs") "prov-ok" >> putStrLn "POS-PROVENANCE-NORMAL"
  need (isRight (validateMcpRequest (toolsCall [("depth", jNum 4), ("epoch", jNum 0), ("symbol", jStr "x")]))) "nested-ok" >> putStrLn "POS-TOOLSCALL-NESTED-VALID"
  store <- newStore; _ <- baseEpoch store [] []
  rOk <- checkMcpRequestEpoch store (reqEpoch 0)
  need (isRight rOk) "epoch-ok" >> putStrLn "POS-EPOCH-VALID"
  g <- newGate livePausedSession
  rG <- runAction g (GSetCondBp "F.hs" 1 (replicate 512 e2))
  need (isOk rG && isRight (validateSpeculateArgs [TextEdit "F.hs" 1 1 [replicate 1000 em]]) && parseExpr "9223372036854775807" == Right (Lit 9223372036854775807)) "gate-lit" >> putStrLn "POS-GATE-AND-LITERAL"
negChecks = do
  need (dispatch livePausedSession (ReqSetCondBp "F.hs" 1 (replicate 513 e2) Nothing) == (livePausedSession, RespError "bad condition: condition too long")) "cond-over" >> putStrLn "NEG-COND-OVER-BYTES"
  need (dispatch livePausedSession (ReqSetBreakpoints (replicate 4097 'a') [1]) == (livePausedSession, RespError "source path too long (max 4096)")) "src-over" >> putStrLn "NEG-SOURCE-OVER-BOUND"
  need (dispatch livePausedSession (ReqSetBreakpoints "" [1]) == (livePausedSession, RespError "missing source")) "src-empty" >> putStrLn "NEG-SOURCE-EMPTY"
  need (all (== Nothing) (map symIdFromString ["1.2.3", "1.2.0.3.4", "-1.2.0.3", "0x1.2.0.3", "1.2.3.3", "18446744073709551616.0.0.0", ""])) "sym-bad" >> putStrLn "NEG-SYMID-MALFORMED"
  need (isLeft (parseExpr (replicate 100 '9'))) "lit-huge" >> putStrLn "NEG-LITERAL-OVER-CAP"
  need (isLeft (validateMcpRequest (toolsCall [("epoch", jNum (-1))])) && isLeft (validateMcpRequest (toolsCall [("depth", jNum 33)]))) "nested-bad" >> putStrLn "NEG-TOOLSCALL-NESTED-REFUSED"
  store <- newStore; _ <- baseEpoch store [] []
  rOver <- checkMcpRequestEpoch store (reqEpoch 18446744073709551616)
  rStale <- checkMcpRequestEpoch store (reqEpoch 999)
  need (fst (rpcCodeMsg rOver) == (-32000) && "out of range" `isInfixOf` snd (rpcCodeMsg rOver) && fst (rpcCodeMsg rStale) == (-32000)) "epoch-bad" >> putStrLn "NEG-EPOCH-RANGE-REFUSED"
  g <- newGate livePausedSession; d0 <- gateDigest g
  rG <- runAction g (GSetCondBp "F.hs" 1 (replicate 400 em)); d1 <- gateDigest g
  need (isErrMsg "bad condition: condition too long" rG && d0 == d1) "gate-refuse" >> putStrLn "NEG-GATE-COND-REFUSED-INTACT"
main = getArgs >>= \args -> case args of
  ["reg"] -> regChecks
  ["pos"] -> posChecks
  ["neg"] -> negChecks
  _ -> die "usage"
'''
TOKENS = ["REG-COND-BYTE-GATE", "REG-EVAL-BYTE-GATE", "REG-PROVENANCE-NO-WRAP", "REG-TOOLSCALL-NESTED-DEPTH", "REG-EPOCH-NO-WRAP", "REG-REPLACEMENT-BYTE-GATE", "REG-SYMID-DIGIT-CAP", "POS-COND-BYTE-BOUNDARY", "POS-SOURCE-BOUNDARY", "POS-SYMID-BOUNDARIES", "POS-PROVENANCE-NORMAL", "POS-TOOLSCALL-NESTED-VALID", "POS-EPOCH-VALID", "POS-GATE-AND-LITERAL", "NEG-COND-OVER-BYTES", "NEG-SOURCE-OVER-BOUND", "NEG-SOURCE-EMPTY", "NEG-SYMID-MALFORMED", "NEG-LITERAL-OVER-CAP", "NEG-TOOLSCALL-NESTED-REFUSED", "NEG-EPOCH-RANGE-REFUSED", "NEG-GATE-COND-REFUSED-INTACT"]
JAVA = "import java.nio.file.*; public class ReceiptProbe { public static void main(String[] a) throws Exception { String s = Files.readString(Path.of(a[0])); int ok = 0;\nfor (String t : new String[]{" + ", ".join('"' + t + '"' for t in TOKENS) + "}) { if (!s.contains(t)) throw new AssertionError(\"missing \" + t); ok++; } System.out.println(\"JAVA-OK \" + ok); } }\n"
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def sdk_env() -> dict:
    env = dict(os.environ); sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"
    if Path(sdk).is_dir(): env["LIBRARY_PATH"] = (sdk + os.pathsep + env.get("LIBRARY_PATH", "")) if env.get("LIBRARY_PATH") else sdk
    return env
def build_harness(ghc: str) -> Path:
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if HBIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return HBIN
    BUILD.mkdir(parents=True, exist_ok=True); HOBJ.mkdir(parents=True, exist_ok=True); (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints", "-threaded", "-rtsopts", "-package", "ghc", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "unix", f"-i{ROOT}/native-hs/ghcd", f"-i{ROOT}/native-hs/codegen", f"-i{ROOT}/native-hs/declscc", "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(HOBJ), "-o", str(HBIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=sdk_env())
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return HBIN
class DapMcpUnifiedTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w295-g02-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
        cls.hbin = build_harness(ghc); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        cls.out = {m: run([str(cls.hbin), m], cls.work, timeout=300) for m in ("reg", "pos", "neg")}
    def check(self, mode, *tokens):
        p = self.out[mode]; self.assertEqual(p.returncode, 0, p.stderr[-1500:]); [self.assertIn(t, p.stdout) for t in tokens]
    def test_regression_byte_gates_wrap_and_nested_schema(self) -> None:
        self.check("reg", "REG-COND-BYTE-GATE", "REG-EVAL-BYTE-GATE", "REG-PROVENANCE-NO-WRAP", "REG-TOOLSCALL-NESTED-DEPTH", "REG-EPOCH-NO-WRAP", "REG-REPLACEMENT-BYTE-GATE", "REG-SYMID-DIGIT-CAP")
    def test_positive_boundaries_and_valid_epoch(self) -> None:
        self.check("pos", "POS-COND-BYTE-BOUNDARY", "POS-SOURCE-BOUNDARY", "POS-SYMID-BOUNDARIES", "POS-PROVENANCE-NORMAL", "POS-TOOLSCALL-NESTED-VALID", "POS-EPOCH-VALID", "POS-GATE-AND-LITERAL")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        receipt = self.work / "receipt.txt"; receipt.write_text("\n".join(p.stdout for p in self.out.values()) + "\n", encoding="utf-8")
        src = self.work / "ReceiptProbe.java"; src.write_text(JAVA, encoding="utf-8")
        cp = cached_javac([src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "ReceiptProbe", str(receipt)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, f"JAVA-OK {len(TOKENS)}"), out.stderr[-1000:])
    def test_negative_refusals_leave_state_intact(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.check("neg", "NEG-COND-OVER-BYTES", "NEG-SOURCE-OVER-BOUND", "NEG-SOURCE-EMPTY", "NEG-SYMID-MALFORMED", "NEG-LITERAL-OVER-CAP", "NEG-TOOLSCALL-NESTED-REFUSED", "NEG-EPOCH-RANGE-REFUSED", "NEG-GATE-COND-REFUSED-INTACT")
if __name__ == "__main__": unittest.main()
