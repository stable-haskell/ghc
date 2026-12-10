#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s6c: WasmGC deterministic multi-module linking triad.

Regression: the same linked program assembled with imports/exports
in opposite collection orders (call indices adjusted to keep each
call on its target) emitted different .wasm bytes via writeWasm,
permuted custom sections framed in input order via planSections,
and names followed declaration order.  Positive (+): canonicalize
sorts imports (module,name,sig) and exports (name,kind,index),
remaps call/start/export/elem indices through the permutation,
sorts name entries by index and custom sections by payload, and
mergeAbiImports collapses exact cross-module duplicate imports;
permuted twins then emit byte-identical .wasm across runs.
Negative (-): duplicate import (module,name), duplicate export
name, out-of-range function refs, and conflicting ABI imports
(same module/name, different descriptor) refuse fail-closed.
Harness links real WasmGc{Ast,Leb128,Verifier,BinaryWriter,
AbiImport}; a synthesized temp cabal package also builds the two
owned modules -Wall -Werror.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"
BIN = ROOT / ".build/w276-s6c/harness"; FILES = ("WasmGcAst.hs", "WasmGcLeb128.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs", "WasmGcAbiImport.hs")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as B
import Data.Word (Word32)
import WasmGcAst
import WasmGcBinaryWriter
import WasmGcAbiImport
sigA, sigZ :: FuncType; sigA = FuncType [VT_I32] [VT_I32]; sigZ = FuncType [] [VT_I32]
impA, impZ :: WasmImport; impA = WasmImport "alpha" "a" sigA; impZ = WasmImport "zeta" "z" sigZ
types :: [RecGroup]
types = [RecGroup [SubType True [] (CT_Func sigZ)], RecGroup [SubType True [] (CT_Func sigA)]]
mkMod :: [WasmImport] -> Word32 -> Word32 -> [WasmExport] -> WasmModule
mkMod imps ca cz exps = WasmModule types imps
  [WasmFunc 1 [] [I_LocalGet 0, I_Call ca] "first", WasmFunc 0 [] [I_Call cz] "second"] [] exps Nothing [] [] []
modZA, modAZ :: WasmModule
modZA = mkMod [impZ, impA] 1 0 [ExpFunc "zmain" 3, ExpFunc "amain" 2]
modAZ = mkMod [impA, impZ] 0 1 [ExpFunc "amain" 2, ExpFunc "zmain" 3]
tag :: Show a => Either String a -> String; tag (Left e) = "Left " ++ e; tag (Right v) = "Right " ++ show v
lenE :: Either String B.ByteString -> String; lenE (Left e) = "Left " ++ e; lenE (Right b) = show (B.length b)
canon :: WasmModule -> WasmModule; canon m = case canonicalizeModule m of Right c -> c; Left e -> error e
abi1, abi2 :: [AbiImport]
abi1 = [AbiImport "zeta" "z" (DescFunc 1), AbiImport "alpha" "a" (DescFunc 0), AbiImport "alpha" "a" (DescFunc 0)]
abi2 = [AbiImport "alpha" "a" (DescFunc 0), AbiImport "zeta" "z" (DescFunc 1)]
main :: IO ()
main = do
  let detA = writeWasmDeterministic modZA; detB = writeWasmDeterministic modAZ
      c = canon modZA
      dupImp = canonicalizeModule (modZA {wmImports = [impA, impA {wiType = sigZ}]})
      dupExp = canonicalizeModule (modZA {wmExports = [ExpFunc "x" 2, ExpFunc "x" 3]})
      badMod = modZA {wmFuncs = [WasmFunc 1 [] [I_LocalGet 0, I_Call 99] "first"]}
      elemC = case canonicalizeModule (modZA {wmElems = [WasmElem [3, 2]]}) of
                Right m -> case wmElems m of [seg] -> show (weFuncIdxs seg); _ -> "bad"
                Left e -> "Left " ++ e
  mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v))
    [ ("plain-differ", show (writeWasm modZA /= writeWasm modAZ))
    , ("det-equal", show (detA == detB && detA == writeWasmDeterministic modZA))
    , ("det-len", lenE detA)
    , ("canon-imports", show [(wiModule w, wiName w) | w <- wmImports c])
    , ("canon-exports", show [n | ExpFunc n _ <- wmExports c])
    , ("canon-bodies", show (map wfBody (wmFuncs c)) ++ " start=" ++ show (wmStart c))
    , ("elem-canon", elemC)
    , ("name-entries", show (sortNameEntries [(3, "second"), (2, "first"), (3, "dup"), (2, "a-first")]))
    , ("custom-perm", show (planSections [(0, [8]), (1, [1]), (0, [4])] == planSections [(0, [4]), (0, [8]), (1, [1])]))
    , ("abi-merge", tag (mergeAbiImports abi1))
    , ("abi-det-equal", show (encodeImportSectionDeterministic abi1 == encodeImportSectionDeterministic abi2))
    , ("abi-exports-det", show (encodeExportSectionDeterministic [AbiExport "run" EkFunc 2, AbiExport "cb" EkTable 0] == encodeExportSectionDeterministic [AbiExport "cb" EkTable 0, AbiExport "run" EkFunc 2]))
    , ("abi-conflict", tag (mergeAbiImports [AbiImport "alpha" "a" (DescFunc 0), AbiImport "alpha" "a" (DescFunc 1)]))
    , ("abi-dup-export", tag (encodeExportSectionDeterministic [AbiExport "x" EkFunc 0, AbiExport "x" EkFunc 1]))
    , ("dup-import", tag dupImp)
    , ("dup-export", tag dupExp)
    , ("bad-ref", tag (canonicalizeModule badMod))
    ]
'''
def run(cmd, cwd, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=900, env=env)
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def build_harness(work: Path) -> Path:
    ghc = os.environ.get("GHC") or shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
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
    (src / "w276s6c.cabal").write_text("cabal-version: 3.0\nname: w276s6c\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\n"
      "library\n  exposed-modules: WasmGcAst, WasmGcLeb128, WasmGcVerifier, WasmGcBinaryWriter, WasmGcAbiImport\n  hs-source-dirs: .\n"
      "  ghc-options: " + " ".join(FLAGS) + "\n  build-depends: base, bytestring, containers\n  default-language: Haskell2010\n", encoding="utf-8")
    env = {**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    proc = run([cabal, "build", "lib:w276s6c", f"--builddir={work / 'cabal-dist'}"], src, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
class DeterministicNamesTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w276s6c-"); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work)
        proc = run([str(cls.bin)], cls.work); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_permuted_twins_byte_identical(self) -> None:
        self.assertEqual(self.out["plain-differ"], "True")
        self.assertEqual(self.out["det-equal"], "True"); self.assertGreater(int(self.out["det-len"]), 40)
        self.assertEqual(self.out["custom-perm"], "True")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_sorted_and_remapped(self) -> None:
        o = self.out
        self.assertEqual(o["canon-imports"], '[("alpha","a"),("zeta","z")]')
        self.assertEqual(o["canon-exports"], '["amain","zmain"]')
        self.assertIn("I_Call 0", o["canon-bodies"]); self.assertIn("I_Call 1", o["canon-bodies"])
        self.assertEqual(o["elem-canon"], "[2,3]")
        self.assertEqual(o["name-entries"], '[(2,"a-first"),(3,"dup")]')
        self.assertIn('aiModule = "alpha"', o["abi-merge"])
        self.assertEqual(o["abi-merge"].count("AbiImport"), 2)
        self.assertEqual(o["abi-det-equal"], "True"); self.assertEqual(o["abi-exports-det"], "True")
    def test_3_negative_conflicts_refused(self) -> None:
        for key, needle in [("abi-conflict", "abi-import: duplicate import alpha.a"), ("abi-dup-export", "duplicate export name x"),
                            ("dup-import", "writer: duplicate import alpha.a"), ("dup-export", "writer: duplicate export name x"),
                            ("bad-ref", "writer: function index out of range: 99")]:
            self.assertTrue(self.out[key].startswith("Left "), key)
            self.assertIn(needle, self.out[key], key)
if __name__ == "__main__":
    unittest.main()
