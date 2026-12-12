#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w298-p04 PureTH prim/lift triad (TH_StringPrimL, T15843/qq009/T20842/T9022/T24750).

Regression: ``$(litE (stringPrimL [97]))`` / ``lift <lit>`` expansions
stayed as unreduced ``SpliceE``/``AppE`` (probe at d0ef3d9b5), and the
CAS-cache driver path bypassed ``expandUnit`` entirely, so a safe
immutable byte literal had no construction path except the banned
``Addr#`` name. Positive (+): checked byte construction + litE/lift/
stringPrimL reduction, tuple-section/typed-quote/Do/GADT/name-quote
constructors. Negative (-): out-of-range bytes, tuple arity < 2,
``Addr#`` (CatForeignPtr) and ``unsafePerformIO`` (CatUnsafePerform)
--- real arbitrary IO stays fail-closed through the gate.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w298-p04", ROOT / ".build/w298-p04/harness", ROOT / ".build/w298-p04/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("PureThBcoV2Eval.hs", "PureThDerive.hs", "PureThReify.hs", "PureThMain.hs")]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import PureThAst
import PureThBcoV2Eval
import PureThDerive
import PureThImpurityGate
import PureThReify
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith m = do hPutStrLn stderr m; exitFailure
v n = VarE (mkNameQ Nothing n)
litE' l = AppE (v "litE") (LitE l)
bytesL bs = AppE (v "stringPrimL") (ListE [LitE (IntegerL b) | b <- bs])
expOf e = case expandExp defaultEvalConfig e of Left m -> "LEFT " ++ m; Right x -> "RIGHT " ++ renderExp x
gateOf e = case checkExp (1, 1) e of GateClean -> "CLEAN"; GateRefused ds -> "REFUSED " ++ show (map diagCategory ds)
nmOf r = case r of Left e -> "LEFT " ++ show e; Right n -> "RIGHT " ++ nameBase n
main = getArgs >>= \args -> case args of
  ["prim"] -> mapM_ putStrLn [show (stringPrimLChecked [0, 255]), show (stringPrimLChecked [256]), show (stringPrimLChecked [-1]), show (litBytes (StringPrimL "\255")), show (litBytes (StringPrimL "\256")), show (isImmutableLit (StringPrimL "ab")), show (renderExp (litE (StringPrimL "ab")))]
  ["expand"] -> mapM_ putStrLn [expOf (litE' (StringPrimL "a")), expOf (litE' (StringPrimL "\256")), expOf (AppE (v "lift") (LitE (IntegerL 42))), expOf (bytesL [97, 98]), expOf (bytesL [256]), expOf (AppE (v "litE") (bytesL [97])), expOf (SpliceE UntypedSplice "litE (stringPrimL [97])" (AppE (v "litE") (bytesL [97]))), expOf (SpliceE UntypedSplice "unsafePerformIO x" (AppE (v "unsafePerformIO") (v "x"))), expOf (SpliceE UntypedSplice "runIO x" (AppE (v "runIO") (v "x")))]
  ["shapes"] -> mapM_ putStrLn [nmOf (tupleTypeName 2), nmOf (tupleTypeName 3), nmOf (tupleTypeName 1), nmOf (tupleDataName 2), nmOf (unboxedTupleTypeName 2), nmOf (unboxedSumTypeName 2), nmOf (unboxedSumTypeName 0), renderExp (tupleSectionExp [Just (LitE (IntegerL 909)), Nothing]), renderExp (typedQuoteExp (unboxedTupleExp [Just (LitE (CharL 'c')), Nothing])), renderDec (gadtDataD (mkNameQ Nothing "MyData") [(mkNameQ Nothing "D1", []), (mkNameQ Nothing "D2", [ConT (mkNameQ Nothing "Bool")])]), renderExp (doExp [LetS [ValD (VarP (mkNameQ Nothing "x")) (NormalB (LitE (IntegerL 5))) []], NoBindS (returnExp (v "x"))])]
  ["gate"] -> mapM_ putStrLn [gateOf (LitE (StringPrimL "a")), gateOf (litE (StringPrimL "a")), gateOf (VarE (mkNameQ (Just "GHC.Exts") "Addr#")), gateOf (VarE (mkNameQ Nothing "unsafePerformIO")), gateOf (VarE (mkNameQ Nothing "runIO"))]
  _ -> failWith "usage"
'''
PROBE = "public class Probe { public static void main(String[] a) { System.out.println(\"probe-ok\"); } }\n"
def run(cmd, cwd, timeout=300):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else "") or shutil.which("ghc") or ""
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    env = dict(os.environ); sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"
    if Path(sdk).is_dir(): env["LIBRARY_PATH"] = sdk + os.pathsep + env.get("LIBRARY_PATH", "")
    pkgs = [x for p in "base containers bytestring".split() for x in ("-package", p)]
    cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wcompat", *pkgs, f"-i{ROOT / 'native-hs/mstg'}", f"-i{ROOT / 'native-hs/codegen'}", f"-i{ROOT / 'native-hs/jstg'}", "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class PureThPrimLiftTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w298-p04-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
    def lines(self, mode: str) -> list[str]:
        p = run([str(self.bin), mode], self.work, timeout=120); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); return p.stdout.strip().splitlines()
    def test_regression_litE_stringPrimL_reduces(self) -> None:
        e = self.lines("expand")
        self.assertEqual(e[0], 'RIGHT "a"#')  # pre-fix: unreduced AppE (litE (StringPrimL "a"))
        self.assertEqual(e[5], 'RIGHT "a"#'); self.assertEqual(e[6], 'RIGHT "a"#')  # $(litE (stringPrimL [97])) -> literal
    def test_positive_pure_lift_and_shapes(self) -> None:
        p = self.lines("prim")
        self.assertIn('Right (StringPrimL "\\NUL\\255")', p[0]); self.assertEqual(p[3], "Just [255]"); self.assertEqual(p[5], "True")
        e = self.lines("expand"); self.assertEqual(e[2], "RIGHT 42"); self.assertEqual(e[3], 'RIGHT "ab"#')
        s = self.lines("shapes")
        self.assertEqual(s[:2], ["RIGHT (,)", "RIGHT (,,)"]); self.assertEqual(s[3], "RIGHT (,)")
        self.assertEqual(s[4], "RIGHT (#,#)"); self.assertEqual(s[5], "RIGHT Sum2#")
        self.assertIn("(909,_)", s[7]); self.assertIn("[||", s[8]); self.assertIn("data MyData", s[9]); self.assertIn("return", s[10])
        src = self.work / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([src], javac_bin=str(self.jdk / "javac") if (self.jdk / "javac").is_file() else None)
        out = run([str(self.jdk / "java"), "-cp", str(cp), "Probe"], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "probe-ok"), out.stderr[-1000:])
    def test_negative_bytes_arity_and_impurity_fail_closed(self) -> None:
        p = self.lines("prim")
        self.assertIn("byte out of range: 256", p[1]); self.assertIn("byte out of range: -1", p[2]); self.assertEqual(p[4], "Nothing")
        e = self.lines("expand")
        self.assertTrue(e[1].startswith("LEFT")); self.assertIn("256", e[4]); self.assertTrue(e[7].startswith("LEFT")); self.assertTrue(e[8].startswith("LEFT"))
        s = self.lines("shapes")
        self.assertIn("tuple arity must be at least 2: 1", s[2]); self.assertIn("unboxed sum arity", s[6])
        g = self.lines("gate")
        self.assertEqual(g[0], "CLEAN"); self.assertEqual(g[1], "CLEAN")
        self.assertEqual(g[2], "REFUSED [CatForeignPtr]"); self.assertEqual(g[3], "REFUSED [CatUnsafePerform]"); self.assertEqual(g[4], "REFUSED [CatRunIO]")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
