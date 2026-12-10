# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s10c triad: sorted symbol/global tables + linkage determinism.
Regression (-before): only const globals were canonicalized (W275 refill), so
permuted mutable globals/functions/aliases encoded to different bytes.
Positive (+): permuted module -> byte-identical .bc; opt/llvm-dis 21 verify;
IR lists globals/aliases/functions name-sorted, internal != external linkage.
Negative (-): duplicate name across tables (external global vs internal fn)
refuses; flipping linkage changes bytes; truncated .bc fails the verifier."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
HARNESS = r'''
module Main (main) where
import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import System.Environment (getArgs)
import System.Exit (exitFailure)
i32,i64,i8 :: LlvmType; i32=TyInt 32; i64=TyInt 64; i8=TyInt 8
c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)
g :: String -> Linkage -> Bool -> LlvmType -> Maybe LlvmConst -> LlvmGlobal
g n l k t i = LlvmGlobal n l VDefault k t i (Just ".data") Nothing UANone []
f :: String -> Linkage -> Integer -> LlvmFunc
f n l v = LlvmFunc n l VDefault CCC i32 [] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [IRet (Just (i32, c32 v))]])
decl :: String -> Linkage -> LlvmFunc
decl n l = LlvmFunc n l VDefault CCC i32 [] [] [] Nothing Nothing UANone Nothing Nothing
gs :: [LlvmGlobal]; al :: [LlvmAlias]; fs :: [LlvmFunc]
gs = [ g "z_ext" LExternal False i32 Nothing
     , g "a_int" LInternal False i64 (Just (ConstInt i64 0))
     , g "m_priv" LPrivate True (TyArray 2 i8) (Just (ConstArray [ConstInt i8 1, ConstInt i8 2])) ]
al = [ LlvmAlias "z_alias" LExternal VDefault i64 "a_int" UANone
     , LlvmAlias "a_alias" LInternal VDefault i64 "a_int" UANone ]
fs = [ f "z_ext_fn" LExternal 3, f "a_int_fn" LInternal 1, decl "m_decl" LExternalWeak ]
perm :: Bool -> [a] -> [a]
perm r xs = if r then reverse xs else xs
modOf :: Bool -> LlvmModule
modOf r = LlvmModule "arm64-apple-macosx14.0.0" "" "triad"
  (perm r gs) (perm r al) (perm (not r) fs) True
main :: IO ()
main = do
  a <- getArgs
  case a of
    ["emit",o,r] -> BS.writeFile o (encodeModule (modOf (r=="1"))) >> putStrLn "OK"
    ["emitlink",o] -> BS.writeFile o (encodeModule base{modFuncs=map flipL fs}) >> putStrLn "OK"
      where base = modOf False
            flipL fn = if funName fn=="a_int_fn" then fn{funLinkage=LExternal} else fn
    ["dup"] -> do
      r <- try (evaluate (BS.length (encodeModule dupMod))) :: IO (Either SomeException Int)
      case r of { Left e -> putStrLn ("REFUSED: " ++ show e); Right n -> putStrLn ("ACCEPTED " ++ show n) >> exitFailure }
    _ -> putStrLn "usage" >> exitFailure
  where
    dupMod = (modOf False){modFuncs = f "z_ext" LInternal 9 : fs}
'''
def _run(a, t=300): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    cands = [shutil.which("ghc")] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    for c in cands:
        if c and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
class W276LlvmMultiModSymbolsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.work = Path(tempfile.mkdtemp(prefix="w276-s10c-"))
        src = cls.work / "Harness.hs"; src.write_text(HARNESS)
        cls.bin = cls.work / "harness"
        p = _run([_ghc(), "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
                  "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                  "-inative-hs/llvm", "-outputdir", str(cls.work / "obj"), str(src), "-o", str(cls.bin)], 600)
        assert p.returncode == 0, p.stdout.decode()[-3000:]
        for mode, name in (("0", "a.bc"), ("1", "b.bc")):
            q = _run([str(cls.bin), "emit", str(cls.work / name), mode], 120)
            assert q.returncode == 0, q.stdout.decode()[-2000:]
        q = _run([str(cls.bin), "emitlink", str(cls.work / "link.bc")], 120)
        assert q.returncode == 0, q.stdout.decode()[-2000:]
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.work, ignore_errors=True)
    def test_regression_permuted_tables_byte_identical(self):
        self.assertEqual((self.work / "a.bc").read_bytes(), (self.work / "b.bc").read_bytes(),
                         "permuted globals/funcs/aliases must encode identically")
        self.assertTrue((self.work / "a.bc").read_bytes().startswith(b"BC\xc0\xde"))
    def test_positive_sorted_tables_and_linkage_in_ir(self):
        bc = str(self.work / "a.bc")
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [bc], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        ir = _run([_tool("llvm-dis"), bc, "-o", "-"], 120).stdout.decode()
        for needle in ("internal ", "private constant", "@z_ext", "@a_int_fn", "external"):
            self.assertIn(needle, ir)
        self.assertIn("define internal i32 @a_int_fn", ir)
        self.assertIn("define i32 @z_ext_fn", ir)
        self.assertIn("@m_priv = private", ir)
        def pos(name): return ir.index("@" + name)
        self.assertLess(pos("a_int ="), pos("m_priv =")); self.assertLess(pos("m_priv ="), pos("z_ext ="))
        self.assertLess(pos("a_alias ="), pos("z_alias ="))
        self.assertLess(ir.index("define internal i32 @a_int_fn"), pos("z_ext_fn"))
    def test_negative_duplicate_and_linkage_flip_and_truncated(self):
        p = _run([str(self.bin), "dup"], 120).stdout.decode()
        self.assertIn("REFUSED", p); self.assertIn("duplicate symbol name", p)
        self.assertNotEqual((self.work / "link.bc").read_bytes(), (self.work / "a.bc").read_bytes(),
                            "internal->external flip must change encoding (linkage not collapsed)")
        bad = self.work / "trunc.bc"; bad.write_bytes((self.work / "a.bc").read_bytes()[:64])
        self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
