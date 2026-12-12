#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w296 LLVM/CLR emit triad (INV-QUAL-004/007).
Defect: duplicate module symbols collapsed in BitcodeLinter fnMap/syms and linted clean; checkIlAssembly refused dup types but not dup field names/method signatures -- both reach writers as duplicate definitions.
Regression: dup-func module + dup field/signature refused. Positive (+): distinct kinds clean; CIL overloads pass; Java DupOracle agrees on first-repeat order. Negative (-): cross-kind, reported-once, empty-name, renamed-param dups fail closed. Strict -Wall -Werror harness + MstgToLlvmBitcode seal build.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]; WORK = ROOT / ".build" / "w296-g02"
HARNESS = r'''
module Main (main) where
import BitcodeLinter (LintIssue (..), lintModule)
import CilAst
import Control.Monad (when)
import Data.List (isInfixOf)
import JstgToCil (checkIlAssembly)
import LlvmBitcodeAst hiding (IRet)
import MstgToLlvm (auditSymbolUniqueness, duplicateModuleSymbols)
import System.Environment (getArgs)
import System.Exit (exitFailure)
ck :: Bool -> String -> IO ()
ck b n = when (not b) $ putStrLn ("FAIL " ++ n) >> exitFailure
fn :: String -> LlvmFunc
fn n = LlvmFunc n LExternal VDefault CCC TyVoid [] [] [] Nothing Nothing UANone Nothing Nothing
gl :: String -> LlvmGlobal
gl n = LlvmGlobal n LExternal VDefault True (TyInt 64) (Just (ConstInt (TyInt 64) 0)) Nothing Nothing UANone []
al :: String -> String -> LlvmAlias
al n t = LlvmAlias n LExternal VDefault (TyInt 64) t UANone
md :: [LlvmGlobal] -> [LlvmAlias] -> [LlvmFunc] -> LlvmModule
md gs as fs = LlvmModule "arm64-apple-darwin" "" "m" gs as fs False
goodMod, dupFs, mixed, triple, crossKind, emptyDup :: LlvmModule
goodMod = md [gl "g"] [al "a" "g"] [fn "f", fn "h"]
dupFs = md [] [] [fn "f", fn "f"]
mixed = md [gl "f", gl "g"] [al "g" "f"] [fn "f", fn "h", fn "g"]
triple = md [] [] [fn "f", fn "f", fn "f"]
crossKind = md [gl "f"] [] [fn "f"]
emptyDup = md [] [] [fn "", fn ""]
w296 :: [LintIssue] -> Bool
w296 = any (\i -> case i of LintMalformed _ d -> "W296" `isInfixOf` d; _ -> False)
met :: String -> Bool -> CilType -> [(String, CilType)] -> [CilInstr] -> CilMethod
met n st r ps b = CilMethod n r ps st True False True [] Nothing b Nothing False
fld :: String -> CilField
fld n = CilField n TInt64 False True False
td :: [CilField] -> [CilMethod] -> CilTypeDef
td fs ms = CilTypeDef "Ns" "T" True False False sysObject fs ms
asm :: CilTypeDef -> CilAssembly
asm t = CilAssembly "A" (CilVersion 0 0 0 0) [t] Nothing
goodTd, badField, badSig, badSigRenamed :: CilTypeDef
goodTd = td [fld "x", fld "y"]
  [ met "M" True TInt32 [] [ILdcI4 0, IRet], met "M" True TInt64 [("v", TInt64)] [ILdcI8 0, IRet], met "M" False TVoid [] [IRet] ]
badField = td [fld "x", fld "y", fld "x"] []
badSig = td [] [met "M" True TInt32 [] [ILdcI4 0, IRet], met "M" True TInt64 [] [ILdcI8 0, IRet]]
badSigRenamed = td [] [met "M" True TVoid [("a", TInt64)] [IRet], met "M" True TVoid [("b", TInt64)] [IRet]]
main :: IO ()
main = do
  c <- getArgs
  case c of
    ["regression"] -> do
      ck (w296 (lintModule dupFs)) "reg-dup-func-lint"
      ck (auditSymbolUniqueness dupFs == Just "MstgToLlvm: duplicate module symbol: \"f\"") "reg-audit"
      ck (checkIlAssembly (asm badField) == Left "il: duplicate field name: x in Ns.T") "reg-dup-field"
      ck (checkIlAssembly (asm badSig) == Left "il: duplicate method signature: M in Ns.T") "reg-dup-sig"
    ["positive"] -> do
      ck (null (lintModule goodMod)) "pos-lint-clean" >> ck (auditSymbolUniqueness goodMod == Nothing) "pos-audit-clean"
      ck (duplicateModuleSymbols mixed == ["g", "f"]) "pos-dup-order" >> putStrLn "DUPS g,f"
      ck (checkIlAssembly (asm goodTd) == Right ()) "pos-clr-clean"
    ["negative"] -> do
      ck (duplicateModuleSymbols triple == ["f"]) "neg-reported-once"
      ck (w296 (lintModule mixed)) "neg-mixed-lint"
      ck (auditSymbolUniqueness crossKind == Just "MstgToLlvm: duplicate module symbol: \"f\"") "neg-cross-kind"
      ck (duplicateModuleSymbols emptyDup == [""]) "neg-empty-dup"
      ck (checkIlAssembly (asm badSigRenamed) == Left "il: duplicate method signature: M in Ns.T") "neg-renamed-param"
    _ -> ck False "case"
  putStrLn ("CASE-OK " ++ unwords c)
'''
JAVA = r'''
import java.util.*;
public class DupOracle {
  public static void main(String[] a) {
    Set<String> seen = new HashSet<>(), rep = new HashSet<>(); List<String> out = new ArrayList<>();
    for (String s : a) { if (rep.contains(s)) continue; if (!seen.add(s)) { rep.add(s); out.add(s); } }
    System.out.println(String.join(",", out)); } }
'''
def _ghc() -> str:
    cands = sorted(glob.glob("/nix/store/*-ghc-9.14.1/bin/ghc")) + sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")) + [os.environ.get("PINNED_GHC"), shutil.which("ghc")]
    for c in cands:
        if c and Path(c).is_file():
            v = subprocess.run([c, "--version"], capture_output=True, text=True, timeout=60)
            if "9.14" in v.stdout: return c
    raise unittest.SkipTest("no GHC 9.14")
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wmissing-export-lists"]
PKGS = ["base", "array", "bytestring", "containers", "directory", "filepath", "process", "unix"]
INCS = ["-inative-hs/clr", "-inative-hs/jstg", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/codegen"]
def _run(a, env=None, t=1800):
    return subprocess.run(a, cwd=str(ROOT), env=env, capture_output=True, text=True, timeout=t)
class W296Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = _ghc(); cls.env = dict(os.environ)
        sdk = Path("/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk")
        if sdk.is_dir():
            cls.env["LIBRARY_PATH"] = str(sdk / "usr/lib") + ":" + cls.env.get("LIBRARY_PATH", "")
            cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + str(sdk); cls.env["SDKROOT"] = str(sdk)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w296-g02-")); src = cls.tmp / "Harness.hs"; src.write_text(HARNESS)
        (WORK / "obj").mkdir(parents=True, exist_ok=True); (WORK / "bin").mkdir(parents=True, exist_ok=True)
        pkgs = [x for p in PKGS for x in ("-package", p)]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, *INCS, "-main-is", "Main", str(src), "-outputdir", str(WORK / "obj"), "-o", str(WORK / "bin" / "harness")], cls.env)
        cls.bin = WORK / "bin" / "harness"
        cls.seal = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, *INCS, "-c", str(ROOT / "native-hs/llvm/MstgToLlvmBitcode.hs"), "-outputdir", str(WORK / "obj")], cls.env)
        jsrc = cls.tmp / "DupOracle.java"; jsrc.write_text(JAVA); cls.javac = resolve_javac()
        cls.jcls = cached_javac([jsrc], javac_bin=cls.javac, timeout_s=300)
    def case(self, name: str) -> str:
        self.assertEqual(self.build.returncode, 0, (self.build.stdout + self.build.stderr)[-3000:])
        p = _run([str(self.bin), name], self.env, 300)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:]); self.assertIn(f"CASE-OK {name}", p.stdout); return p.stdout
    def test_regression_duplicate_symbols_and_members_refused(self) -> None: self.case("regression")
    def test_positive_clean_kinds_overloads_and_java_oracle(self) -> None:
        out = self.case("positive"); self.assertIn("DUPS g,f", out)
        java = str(Path(self.javac).parent / "java")
        p = subprocess.run([java, "-cp", str(self.jcls), "DupOracle", "f", "g", "g", "f", "h", "g"], cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertEqual(p.stdout.strip(), "g,f")
    def test_negative_cross_kind_once_empty_renamed(self) -> None: self.case("negative")
    def test_strict_builds_and_seal_wiring(self) -> None:
        self.assertEqual(self.seal.returncode, 0, (self.seal.stdout + self.seal.stderr)[-3000:])
        for f, needles in ((ROOT / "native-hs/llvm/MstgToLlvm.hs", ("auditSymbolUniqueness", "duplicateModuleSymbols", "W296 Symbol Uniqueness")),
                           (ROOT / "native-hs/llvm/BitcodeLinter.hs", ("duplicateModuleSymbols", "W296 linter: duplicate module symbol")),
                           (ROOT / "native-hs/llvm/MstgToLlvmBitcode.hs", ("auditSymbolUniqueness canon",)),
                           (ROOT / "native-hs/clr/JstgToCil.hs", ("checkIlDupMembers", "duplicate field name", "duplicate method signature"))):
            text = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, text, f"{f.name}:{n}")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
