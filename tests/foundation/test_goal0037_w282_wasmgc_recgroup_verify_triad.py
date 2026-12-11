#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w282-s9b: WasmGC rec-group prefix-subtyping triad.
Regression: a subtype whose payload disagreed with its supertype
(struct prefix shortened/retyped/mutability-flipped, mutable array
element retyped, function supertype with wrong variance) verified
Right here while wasmtime refuses it ("sub type must match super
type"); an exact-duplicate import also verified Right. Positive
(+): exact-prefix struct subtype, same-rec-group supertype,
contravariant function supertype, and narrowing an immutable
struct field all still verify, unsorted distinct imports verify
and canonicalise sorted. Negative (-): prefix mismatches refuse
at the verifier and through checked writer emission, a struct.get
past the subtype's own field list refuses in the writer dispatch
bound, and duplicate imports (exact or incompatible) refuse.
Harness links real WasmGc{Ast,Leb128,Verifier,BinaryWriter}; a temp
cabal package also builds the owned modules -Wall -Werror."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"
BIN = ROOT / ".build/w282-s9b/harness"; FILES = ("WasmGcAst.hs", "WasmGcLeb128.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs")
HARNESS = r'''
module Main (main) where
import Data.Word (Word32)
import WasmGcAst
import WasmGcBinaryWriter
import WasmGcVerifier
fld :: ValType -> Bool -> FieldType; fld v m = FieldType m (ST_Val v)
refT :: Word32 -> ValType; refT i = VT_Ref (RefType True (HT_Var i))
anyT, funcT :: ValType; anyT = VT_Ref (RefType True HT_Any); funcT = VT_Ref (RefType True HT_Func)
base :: SubType; base = SubType False [] (CT_Struct [fld VT_I32 False, fld VT_I64 False])
grp1 :: SubType -> RecGroup; grp1 s = RecGroup [s]
mkS :: SubType -> WasmModule; mkS s = WasmModule [grp1 base, grp1 s] [] [] [] [] Nothing [] [] []
goodMod, sameMod, shortMod, wrongMod, mutMod, narrMod :: WasmModule
goodMod = mkS (SubType True [0] (CT_Struct [fld VT_I32 False, fld VT_I64 False, fld VT_I32 True]))
sameMod = WasmModule [RecGroup [base, SubType True [0] (CT_Struct [fld VT_I32 False, fld VT_I64 False])]] [] [] [] [] Nothing [] [] []
shortMod = mkS (SubType True [0] (CT_Struct [fld VT_I32 False]))
wrongMod = mkS (SubType True [0] (CT_Struct [fld VT_I64 False, fld VT_I64 False]))
mutMod = mkS (SubType True [0] (CT_Struct [fld VT_I32 True, fld VT_I64 False]))
narrMod = WasmModule [grp1 (SubType False [] (CT_Struct [fld anyT False])), grp1 (SubType True [0] (CT_Struct [fld (VT_Ref (RefType True HT_Eq)) False, fld VT_I32 False]))] [] [] [] [] Nothing [] [] []
arrMod, funcBadMod, funcOkMod :: WasmModule
arrMod = WasmModule [grp1 (SubType False [] (CT_Array (fld VT_I32 True))), grp1 (SubType True [0] (CT_Array (fld VT_I64 True)))] [] [] [] [] Nothing [] [] []
funcBadMod = WasmModule [grp1 (SubType False [] (CT_Func (FuncType [VT_I32] [VT_I32]))), grp1 (SubType True [0] (CT_Func (FuncType [VT_I64] [VT_I32])))] [] [] [] [] Nothing [] [] []
funcOkMod = WasmModule [grp1 (SubType False [] (CT_Func (FuncType [refT 0] [VT_I32]))), grp1 (SubType True [0] (CT_Func (FuncType [funcT] [VT_I32])))] [] [] [] [] Nothing [] [] []
sig0 :: FuncType; sig0 = FuncType [] []
impZ, impA :: WasmImport; impZ = WasmImport "zeta" "z" sig0; impA = WasmImport "alpha" "a" sig0
impMod :: [WasmImport] -> WasmModule; impMod is = WasmModule [grp1 (SubType True [] (CT_Func sig0))] is [] [] [] Nothing [] [] []
dupExactMod, dupSigMod :: WasmModule
dupExactMod = impMod [impA, impA]
dupSigMod = impMod [impA, WasmImport "alpha" "a" (FuncType [VT_I32] [])]
fieldMod :: WasmModule
fieldMod = WasmModule [grp1 (SubType False [] (CT_Struct [fld VT_I32 False])), grp1 (SubType True [0] (CT_Struct [fld VT_I32 False, fld VT_I32 False])), grp1 (SubType True [] (CT_Func (FuncType [] [VT_I32])))] [] [WasmFunc 2 [] [I_RefNull (HT_Var 1), I_StructGet 1 2] ""] [] [] Nothing [] [] []
canon :: WasmModule -> WasmModule; canon m = case canonicalizeModule m of Right c -> c; Left e -> error e
vtag :: Either String WasmModuleSummary -> String; vtag (Left e) = "Left " ++ e; vtag (Right _) = "Right ok"
wtag :: Either String a -> String; wtag (Left e) = "Left " ++ e; wtag (Right _) = "Right ok"
main :: IO ()
main = do
  let unsorted = impMod [impZ, impA]; cm = canon unsorted
  mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v))
    [ ("good-prefix", vtag (verifyWasmModule goodMod))
    , ("same-group-super", vtag (verifyWasmModule sameMod))
    , ("func-contra-ok", vtag (verifyWasmModule funcOkMod))
    , ("imm-field-narrow", vtag (verifyWasmModule narrMod))
    , ("imports-unsorted", vtag (verifyWasmModule unsorted))
    , ("canon-import-order", show [(wiModule w, wiName w) | w <- wmImports cm])
    , ("canon-verifies", vtag (verifyWasmModule cm))
    , ("short-prefix", vtag (verifyWasmModule shortMod))
    , ("wrong-type", vtag (verifyWasmModule wrongMod))
    , ("mut-flip", vtag (verifyWasmModule mutMod))
    , ("array-mut-change", vtag (verifyWasmModule arrMod))
    , ("func-super-bad", vtag (verifyWasmModule funcBadMod))
    , ("writer-wrong-type", wtag (writeWasmEither wrongMod))
    , ("writer-good-prefix", wtag (writeWasmEither goodMod))
    , ("writer-field-bound", wtag (writeWasmEither fieldMod))
    , ("dup-exact-import", vtag (verifyWasmModule dupExactMod))
    , ("dup-sig-import", vtag (verifyWasmModule dupSigMod))
    ]
'''
def run(cmd, cwd, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=900, env=env)
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def build_harness(work: Path) -> Path:
    ghc = shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [W / n for n in FILES] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True); src = work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers".split() for x in ("-package", p)]
    proc = run([ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, f"-i{W}", "-o", str(BIN), "-outputdir", str(BIN.parent / "obj"), str(src)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
def cabal_build(work: Path) -> None:
    cabal = shutil.which("cabal"); assert cabal, "cabal not on PATH"
    src = work / "cabal-src"; src.mkdir(parents=True, exist_ok=True)
    for n in FILES: shutil.copy(W / n, src / n)
    (src / "w282s9b.cabal").write_text("cabal-version: 3.0\nname: w282s9b\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\n"
      "library\n  exposed-modules: WasmGcAst, WasmGcLeb128, WasmGcVerifier, WasmGcBinaryWriter\n  hs-source-dirs: .\n"
      "  ghc-options: " + " ".join(FLAGS) + "\n  build-depends: base, bytestring, containers\n  default-language: Haskell2010\n", encoding="utf-8")
    env = {**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    proc = run([cabal, "build", "lib:w282s9b", f"--builddir={work / 'cabal-dist'}"], src, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
class RecGroupVerifyTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w282s9b-"); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work)
        proc = run([str(cls.bin)], cls.work); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_prefix_mismatch_refused(self) -> None:
        o = self.out
        for key in ("short-prefix", "wrong-type", "mut-flip", "array-mut-change", "func-super-bad"):
            self.assertTrue(o[key].startswith("Left verify-wasmgc: "), key)
            self.assertIn("subtype does not match supertype", o[key], key)
        self.assertIn("subtype does not match supertype", o["writer-wrong-type"])
        self.assertTrue(o["writer-field-bound"].startswith("Left writer: "), o["writer-field-bound"])
        self.assertIn("struct field index out of range", o["writer-field-bound"])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_valid_subtypes_and_imports(self) -> None:
        o = self.out
        for key in ("good-prefix", "same-group-super", "func-contra-ok", "imm-field-narrow", "imports-unsorted", "canon-verifies", "writer-good-prefix"):
            self.assertEqual(o[key], "Right ok", key)
        self.assertEqual(o["canon-import-order"], '[("alpha","a"),("zeta","z")]')
    def test_3_negative_duplicate_imports_refused(self) -> None:
        o = self.out
        self.assertIn("duplicate import alpha.a", o["dup-exact-import"])
        self.assertIn("incompatible import signature for duplicate import alpha.a", o["dup-sig-import"])
if __name__ == "__main__":
    unittest.main()
