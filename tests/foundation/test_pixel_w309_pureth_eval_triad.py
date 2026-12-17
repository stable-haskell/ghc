#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w309 PureTH eval/escape/gate/CAS triad.

Regression: parser escapes fell back to identity (``"\\r"`` decoded as
``"r"``, ``"\\q"`` silently accepted), clause/match ``where`` groups
were invisible to ``expDepth`` so a depth-30 where-chain passed a
bound of 10, and expansion deferred ``[runIO|..|]``/``[unsafePerformIO|..|]``
because only the quasi body, not the quoter name, was gated. Positive
(+): standard escapes decode, the AST/classification probes return
their documented values. Negative (-): unknown escapes, over-deep
where chains, banned quoter names, blank/NUL epoch fingerprints, and
a corrupt trailing-garbage CAS entry all fail closed (recompute,
never a poisoned hit).
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402
BUILD = ROOT / ".build/w309-01"
BIN, MAIN_BIN, OBJ = BUILD / "harness", BUILD / "ghc-pure-th", BUILD / "obj"
SRC = ROOT / "native-hs/mstg"
OWNED = [SRC / n for n in ("PureThParser.hs", "PureThBcoV2Eval.hs", "PureThImpurityGate.hs", "PureThMain.hs", "PureThCasCache.hs")]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import PureThAst
import PureThBcoV2Eval
import PureThCasCache
import PureThParser
import PureThReify (emptyReifyEnv)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith m = do hPutStrLn stderr m; exitFailure
n s = mkNameQ Nothing s
lit i = LitE (IntegerL i)
op a o b = InfixE (Just a) (VarE (n o)) (Just b)
showE (Left e) = "LEFT " ++ show e
showE (Right x) = "RIGHT " ++ renderExp x
expOf e = case expandExp defaultEvalConfig e of Left m -> "LEFT " ++ m; Right x -> "RIGHT " ++ renderExp x
deepWhere :: Int -> [Dec]
deepWhere 0 = []
deepWhere k = [ValD (VarP (n "w")) (NormalB (lit 1)) (deepWhere (k - 1))]
deepCase :: Int -> Exp
deepCase k = CaseE (lit 5) [Match (VarP (n "y")) (NormalB (VarE (n "y"))) (deepWhere k)]
main = getArgs >>= \args -> case args of
  ["esc"] -> mapM_ putStrLn [showE (parseExp "\"a\\rb\""), showE (parseExp "\"a\\0b\""), showE (parseExp "\"a\\qb\""), showE (parseExp "\"a\\\\b\""), showE (parseExp "'\\r'"), showE (parseExp "'\\q'"), show (mkEpoch "\v" "r" "c"), show (mkEpoch "a\NULb" "r" "c"), show (evalSpliceInt defaultEvalConfig (op (lit 1) "quot" (lit 0))), show (evalSpliceInt (defaultEvalConfig { ecFuel = -5 }) (lit 1))]
  ["depth"] -> mapM_ putStrLn [case expandExp (defaultEvalConfig { ecMaxDepth = 10 }) (deepCase 30) of Left m -> "LEFT " ++ m; Right _ -> "RIGHT admitted", show (evalSpliceInt (defaultEvalConfig { ecMaxDepth = 10 }) (deepCase 30)), show (evalSpliceInt defaultEvalConfig (deepCase 3)), case expandExp defaultEvalConfig (deepCase 3) of Left m -> "LEFT " ++ m; Right _ -> "RIGHT admitted"]
  ["quasi"] -> mapM_ putStrLn [expOf (QuasiE "pq" "blah"), expOf (QuasiE "runIO" "pure"), expOf (QuasiE "unsafePerformIO" "pure"), expOf (QuasiE "pq" "runIO x"), expOf (QuasiE "sql" "SELECT 1")]
  ["key"] -> case parseSpliceUnit "$(6 * 7)" of Right (UnitSplice _ e) -> let k = spliceKey e emptyReifyEnv in putStrLn (ckExprHash k ++ "-" ++ ckEnvHash k); _other -> failWith "key parse"
  _ -> failWith "usage"
'''
PROBE = "public class Probe { public static void main(String[] a) { System.out.println(\"probe-ok\"); } }\n"
def run(cmd, cwd, timeout=300):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); env = os.environ.get("PINNED_GHC") or ""
    return env if env and Path(env).is_file() else (hits[-1] if hits else "") or shutil.which("ghc") or ""
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/javac")); return Path(hits[-1]).parent if hits else Path(shutil.which("javac") or "").parent
def build() -> None:
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and MAIN_BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    env = dict(os.environ); env.pop("GHCRTS", None)
    sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"
    if Path(sdk).is_dir(): env["LIBRARY_PATH"] = sdk + os.pathsep + env.get("LIBRARY_PATH", "")
    pkgs = [x for p in "base containers bytestring directory filepath process".split() for x in ("-package", p)]
    common = [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wcompat", *pkgs, f"-i{SRC}", f"-i{ROOT / 'native-hs/codegen'}", f"-i{ROOT / 'native-hs/jstg'}", "-outputdir", str(OBJ)]
    for main, out in ((BUILD / "Harness.hs", BIN), (SRC / "PureThMain.hs", MAIN_BIN)):
        proc = subprocess.run([*common, "-main-is", "Main", str(main), "-o", str(out)], capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=env)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8")
class PureThEvalTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w309-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        build(); cls.jdk = find_jdk(); assert (cls.jdk / "javac").is_file(), "temurin javac not found"
    def lines(self, mode: str) -> list[str]:
        p = run([str(BIN), mode], self.work, timeout=120); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); return p.stdout.strip().splitlines()
    def test_regression_escapes_depth_and_quoter_names(self) -> None:
        e = self.lines("esc")
        self.assertEqual(e[0], 'RIGHT "a\\rb"'); self.assertEqual(e[1], 'RIGHT "a\\NULb"'); self.assertEqual(e[4], "RIGHT '\\r'")
        d = self.lines("depth")
        self.assertTrue(d[0].startswith("LEFT splice nesting depth")); self.assertIn("SpliceTooDeep 34 10", d[1])
        q = self.lines("quasi")
        self.assertEqual(q[0], "RIGHT [pq|blah|]"); self.assertTrue(q[1].startswith("LEFT")); self.assertTrue(q[2].startswith("LEFT"))
    def test_positive_valid_escapes_shallow_where_and_custom_quoter(self) -> None:
        e = self.lines("esc"); self.assertEqual(e[3], 'RIGHT "a\\\\b"')
        d = self.lines("depth"); self.assertEqual(d[2], "Right 5"); self.assertEqual(d[3], "RIGHT admitted")
        q = self.lines("quasi"); self.assertEqual(q[4].startswith("RIGHT"), True)
        src = self.work / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([src], javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "Probe"], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "probe-ok"), out.stderr[-1000:])
    def test_negative_unknown_escape_blank_epoch_and_corrupt_cache(self) -> None:
        e = self.lines("esc")
        self.assertIn("invalid escape sequence in string", e[2]); self.assertIn("invalid escape sequence in character literal", e[5])
        self.assertIn("BlankCompilerFingerprint", e[6]); self.assertIn("BlankCompilerFingerprint", e[7])
        self.assertIn("quot by zero", e[8]); self.assertIn("FuelExhausted (-5)", e[9])
        self.assertTrue(self.lines("quasi")[3].startswith("LEFT"))
        key = self.lines("key")[0]; cache = self.work / "cas"; cache.mkdir(exist_ok=True)
        splice = self.work / "s.hs"; splice.write_text("$(6 * 7)\n", encoding="utf-8")
        entry = cache / f"{key}.cache"; entry.write_text("999garbage", encoding="utf-8")
        p = run([str(MAIN_BIN), "--expand", f"--cas-dir={cache}", str(splice)], self.work, timeout=120)
        self.assertEqual((p.returncode, p.stdout.strip()), (0, "42"), p.stdout + p.stderr)
        entry.write_text("41\n", encoding="utf-8")
        p = run([str(MAIN_BIN), "--expand", f"--cas-dir={cache}", str(splice)], self.work, timeout=120)
        self.assertEqual((p.returncode, p.stdout.strip()), (0, "41"), p.stdout + p.stderr)
if __name__ == "__main__":
    unittest.main()
