#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w279-s9b: WasmGC canonical determinism + rec-group fuzz triad.
Regression: permuted twins (type groups, defined functions, imports,
exports, elems in opposite orders, indices adjusted) emitted different
bytes via writeWasmDeterministic because the type and function tables
kept declaration order; a singleton struct field referencing a later
singleton group verified RIGHT. Positive (+): canonicalisation sorts
type groups topologically by erased encoding and defined functions by
(name, erased body), remapping every type/function immediate, so twins
and re-canonicalisation are byte-identical and still verify; mutual
references inside one rec group verify. Negative (-): cross-group
forward heap reference (AST and bytes), empty rec group, and an
out-of-range heap type in deterministic emission refuse fail-closed.
Harness links real WasmGc{Ast,Leb128,Verifier,BinaryWriter}; a temp
cabal package also builds the owned modules -Wall -Werror."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"
BIN = ROOT / ".build/w279-s9b/harness"; FILES = ("WasmGcAst.hs", "WasmGcLeb128.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as B
import Data.Word (Word32)
import System.Environment (getArgs)
import WasmGcAst
import WasmGcBinaryWriter
import WasmGcVerifier
sigI, sigR :: FuncType; sigI = FuncType [VT_I32] [VT_I32]; sigR = FuncType [] [VT_I32]
arrT :: CompositeType; arrT = CT_Array (FieldType False (ST_Val VT_I32))
structRef :: Word32 -> CompositeType
structRef i = CT_Struct [FieldType True (ST_Val (VT_Ref (RefType True (HT_Var i))))]
grp :: CompositeType -> RecGroup; grp c = RecGroup [SubType True [] c]
impA, impB :: WasmImport; impA = WasmImport "alpha" "a" sigI; impB = WasmImport "zeta" "z" sigR
glob :: Word32 -> WasmGlobal; glob i = WasmGlobal False (VT_Ref (RefType True (HT_Var i))) [I_RefNull (HT_Var i)]
mkX, mkY :: WasmModule
mkX = WasmModule [grp (CT_Func sigI), grp (CT_Func sigR), grp (structRef 3), grp arrT] [impA, impB]
  [WasmFunc 1 [] [I_Call 1] "bfunc", WasmFunc 0 [] [I_LocalGet 0, I_Call 0] "afunc"] [glob 3]
  [ExpFunc "zexp" 2, ExpFunc "aexp" 3] Nothing [WasmElem [3, 2]] [] []
mkY = WasmModule [grp arrT, grp (structRef 0), grp (CT_Func sigR), grp (CT_Func sigI)] [impB, impA]
  [WasmFunc 3 [] [I_LocalGet 0, I_Call 1] "afunc", WasmFunc 2 [] [I_Call 0] "bfunc"] [glob 0]
  [ExpFunc "aexp" 2, ExpFunc "zexp" 3] Nothing [WasmElem [2, 3]] [] []
canon :: WasmModule -> WasmModule; canon m = case canonicalizeModule m of Right c -> c; Left e -> error e
fwdMod, mutMod, emptyMod :: WasmModule
fwdMod = WasmModule [grp (structRef 1), grp arrT] [] [] [] [] Nothing [] [] []
mutMod = WasmModule [RecGroup [SubType True [] (structRef 1), SubType True [] (structRef 0)]] [] [] [] [] Nothing [] [] []
emptyMod = WasmModule [RecGroup []] [] [] [] [] Nothing [] [] []
tag :: Show a => Either String a -> String; tag (Left e) = "Left " ++ e; tag (Right v) = "Right " ++ show v
vtag :: Either String WasmModuleSummary -> String; vtag (Left e) = "Left " ++ e; vtag (Right _) = "Right ok"
main :: IO ()
main = do
  (path : _) <- getArgs
  bs <- B.readFile path
  let dx = writeWasmDeterministic mkX; dy = writeWasmDeterministic mkY; c = canon mkX
      badTy = mkX {wmGlobals = [glob 99]}
  mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v))
    [ ("det-equal", show (dx == dy))
    , ("det-idem", show (dx == writeWasmDeterministic c))
    , ("det-verifies", vtag (verifyWasmGcBytes (case dx of Right b -> b; Left e -> error e)))
    , ("canon-func-names", show (map wfName (wmFuncs c)))
    , ("canon-exports", show [n | ExpFunc n _ <- wmExports c])
    , ("canon-types", show (length (flattenTypes (wmTypes c))))
    , ("fwd-ast", vtag (verifyWasmModule fwdMod))
    , ("mutual-rec", vtag (verifyWasmModule mutMod))
    , ("empty-rec", vtag (verifyWasmModule emptyMod))
    , ("bytes", vtag (verifyWasmGcBytes bs))
    , ("bad-type-idx", tag (writeWasmDeterministic badTy))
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
    (src / "w279s9b.cabal").write_text("cabal-version: 3.0\nname: w279s9b\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\n"
      "library\n  exposed-modules: WasmGcAst, WasmGcLeb128, WasmGcVerifier, WasmGcBinaryWriter\n  hs-source-dirs: .\n"
      "  ghc-options: " + " ".join(FLAGS) + "\n  build-depends: base, bytestring, containers\n  default-language: Haskell2010\n", encoding="utf-8")
    env = {**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    proc = run([cabal, "build", "lib:w279s9b", f"--builddir={work / 'cabal-dist'}"], src, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
def uleb(n):
    b = bytearray()
    while True:
        x, n = n & 0x7F, n >> 7
        b.append(x | 0x80 if n else x)
        if not n: return bytes(b)
def sec(i, p): return bytes([i]) + uleb(len(p)) + p
# func []->[] (idx0); struct (idx1) field (ref null 2) mutable; array i32 (idx2): forward cross-group ref
FWD = (b"\x00asm\x01\x00\x00\x00" + sec(1, uleb(3) + b"\x60\x00\x00" + b"\x5f\x01\x63\x02\x01" + b"\x5e\x7f\x00")
       + sec(3, uleb(1) + uleb(0)) + sec(10, uleb(1) + uleb(2) + b"\x00\x0b"))
class CanonicalDeterminismTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279s9b-"); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work)
        (cls.work / "fwd.wasm").write_bytes(FWD)
        proc = run([str(cls.bin), str(cls.work / "fwd.wasm")], cls.work); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_permuted_twins_byte_identical(self) -> None:
        o = self.out
        self.assertEqual(o["det-equal"], "True"); self.assertEqual(o["det-idem"], "True")
        self.assertEqual(o["det-verifies"], "Right ok"); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_sorted_tables(self) -> None:
        o = self.out
        self.assertEqual(o["canon-func-names"], '["afunc","bfunc"]')
        self.assertEqual(o["canon-exports"], '["aexp","zexp"]'); self.assertEqual(o["canon-types"], "4")
        self.assertEqual(o["mutual-rec"], "Right ok")
    def test_3_negative_malformed_rec_groups_refused(self) -> None:
        o = self.out
        for key in ("fwd-ast", "bytes"):
            self.assertTrue(o[key].startswith("Left verify-wasmgc: "), key)
            self.assertIn("later rec group", o[key], key)
        self.assertIn("empty rec group", o["empty-rec"])
        self.assertTrue(o["bad-type-idx"].startswith("Left "), o["bad-type-idx"])
if __name__ == "__main__":
    unittest.main()
