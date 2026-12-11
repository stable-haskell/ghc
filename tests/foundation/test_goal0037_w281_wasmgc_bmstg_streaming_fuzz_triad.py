#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w281-s9b: WasmGC verifier/writer corrupt-code triad.
Regression: (1) verifier required callee results == caller results for
return_call/return_call_ref, refusing the spec-valid subtype shape
(callee (ref $sub) -> caller (ref null $super); wasmtime accepts it);
(2) writer checkDispatchBounds accepted out-of-range call/return_call
function indices.  Positive (+): exact/subtype tail calls, in-range
nested br/br_if, header-only module, handcrafted valid code section,
deterministic re-emission.  Negative (-): super/arity/type tail-call
mismatches, return_call_ref to a struct type, br/br_if/br_table depths
past the enclosing blocks (live and dead code), truncated code entry,
missing body end, inflated body size, surplus code count, corrupt
tail call in raw bytes, truncated inputs -- all fail closed."""

from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"
BIN = ROOT / ".build/w281-s9b/harness"; FILES = ("WasmGcAst.hs", "WasmGcLeb128.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as B
import Data.Word (Word8, Word32)
import WasmGcAst
import WasmGcBinaryWriter (checkDispatchBounds, writeWasm, writeWasmEither)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)
sig0,sig1,sig2,sig5,sig6 :: FuncType
sig0 = FuncType [] [VT_I32]; sig1 = FuncType [VT_I32] [VT_I32]; sig2 = FuncType [] [VT_I64]
sig5 = FuncType [] [VT_Ref (RefType False (HT_Var 4))]; sig6 = FuncType [] [VT_Ref (RefType True (HT_Var 3))]
types :: [RecGroup]
types = [ RecGroup [SubType True [] (CT_Func sig0)], RecGroup [SubType True [] (CT_Func sig1)], RecGroup [SubType True [] (CT_Func sig2)], RecGroup [SubType False [] (CT_Struct [])], RecGroup [SubType True [3] (CT_Struct [])], RecGroup [SubType True [] (CT_Func sig5)], RecGroup [SubType True [] (CT_Func sig6)] ]
mk :: Word32 -> [Instr] -> WasmModule
mk ty body = WasmModule types [] [WasmFunc 0 [] [I_I32Const 1] "callee0", WasmFunc 2 [] [I_I64Const 2] "calleeBad", WasmFunc ty [] body "main"] [] [] Nothing [] [] []
subMod, superMod, rrefSub :: WasmModule
subMod = WasmModule types [] [WasmFunc 5 [] [I_StructNew 4] "sub", WasmFunc 6 [] [I_ReturnCall 0] "main"] [] [] Nothing [] [] []
superMod = WasmModule types [] [WasmFunc 6 [] [I_RefNull (HT_Var 3)] "super", WasmFunc 5 [] [I_ReturnCall 0] "main"] [] [] Nothing [] [] []
rrefSub = WasmModule types [] [WasmFunc 5 [] [I_StructNew 4] "sub", WasmFunc 6 [] [I_RefFunc 0, I_ReturnCallRef 5] "main"] [] [ExpFunc "main" 1] Nothing [WasmElem [0]] [] []
tag :: Either String a -> String; tag (Left e) = "Left " ++ e; tag (Right _) = "Right"
triple :: WasmModule -> String
triple m = tag (verifyWasmModule m) ++ "|" ++ tag (writeWasmEither m) ++ "|" ++ tag (verifyWasmGcBytes (writeWasm m))
both :: WasmModule -> String; both m = tag (verifyWasmModule m) ++ " || " ++ tag (checkDispatchBounds m)
hdr :: [Word8]; hdr = [0,97,115,109,1,0,0,0]
sec :: Word8 -> [Word8] -> [Word8]; sec i p = i : fromIntegral (length p) : p
bodyOf :: [Word8] -> [Word8]; bodyOf ins = let b = 0 : ins ++ [0x0B] in fromIntegral (length b) : b
bmod1 :: [Word8] -> [Word8]
bmod1 ins = hdr ++ sec 1 [1,0x60,0,1,0x7F] ++ sec 3 [1,0] ++ sec 10 (1 : bodyOf ins)
bmod2 :: [Word8]
bmod2 = hdr ++ sec 1 [2,0x60,0,1,0x7F,0x60,0,1,0x7E] ++ sec 3 [2,1,0] ++ sec 10 (2 : bodyOf [0x42,2] ++ bodyOf [0x12,0])
bytesCases :: [(String, B.ByteString)]
bytesCases =
  [ ("bytes-valid", B.pack (bmod1 [0x41,1]))
  , ("bytes-trunc-entry", B.pack (hdr ++ sec 1 [1,0x60,0,1,0x7F] ++ sec 3 [1,0] ++ sec 10 [1,4,0,0x41]))
  , ("bytes-missing-end", B.pack (hdr ++ sec 1 [1,0x60,0,1,0x7F] ++ sec 3 [1,0] ++ sec 10 (1 : [3,0,0x41,1])))
  , ("bytes-size-inflated", B.pack (hdr ++ sec 1 [1,0x60,0,1,0x7F] ++ sec 3 [1,0] ++ sec 10 (1 : [5,0,0x41,1,0x0B,1])))
  , ("bytes-count-many", B.pack (hdr ++ sec 1 [1,0x60,0,1,0x7F] ++ sec 3 [2,0,0] ++ sec 10 (2 : bodyOf [0x41,1])))
  , ("bytes-br-depth", B.pack (bmod1 [0x02,0x40,0x0C,1,0x0B]))
  , ("bytes-tail-mismatch", B.pack bmod2) ]
main :: IO ()
main = do
  let good = writeWasm (mk 0 [I_ReturnCall 0])
      rows = [ ("tail-ok", triple (mk 0 [I_ReturnCall 0]))
             , ("tail-subtype", triple subMod)
             , ("rcallref-subtype", triple rrefSub)
             , ("tail-super", tag (verifyWasmModule superMod))
             , ("tail-arity", tag (verifyWasmModule (mk 0 [I_ReturnCall 1])))
             , ("rcallref-mismatch", tag (verifyWasmModule ((mk 0 [I_RefFunc 1, I_ReturnCallRef 2]) {wmElems = [WasmElem [1]]})))
             , ("rcallref-badtype", tag (verifyWasmModule (mk 0 [I_ReturnCallRef 3])))
             , ("br-ok", triple (mk 0 [I_Block BT_Empty [I_Block BT_Empty [I_I32Const 1, I_BrIf 1], I_Br 0], I_I32Const 1]))
             , ("br-top", both (mk 0 [I_Br 0]))
             , ("br-inblock", both (mk 0 [I_Block BT_Empty [I_Br 1]]))
             , ("brif-deep", both (mk 0 [I_Block BT_Empty [I_I32Const 1, I_BrIf 2], I_I32Const 1]))
             , ("brtable-bad", both (mk 0 [I_Block BT_Empty [I_I32Const 0, I_BrTable [] 1], I_I32Const 1]))
             , ("br-dead", both (mk 0 [I_Unreachable, I_Br 5]))
             , ("call-oob", tag (checkDispatchBounds (mk 0 [I_Call 99])))
             , ("retcall-oob", tag (checkDispatchBounds (mk 0 [I_ReturnCall 99])))
             , ("header-only", tag (verifyWasmGcBytes (B.pack hdr)))
             , ("trunc0", tag (verifyWasmGcBytes B.empty))
             , ("trunc9", tag (verifyWasmGcBytes (B.take 9 good)))
             , ("trunc-last", tag (verifyWasmGcBytes (B.take (B.length good - 1) good)))
             , ("determinism", show (writeWasmEither subMod == writeWasmEither subMod && verifyWasmGcBytes (writeWasm subMod) /= Left "x")) ]
             ++ [(k, tag (verifyWasmGcBytes b)) | (k, b) <- bytesCases]
  mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v)) rows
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
    (src / "w281s9b.cabal").write_text("cabal-version: 3.0\nname: w281s9b\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\n"
      "library\n  exposed-modules: WasmGcAst, WasmGcLeb128, WasmGcVerifier, WasmGcBinaryWriter\n  hs-source-dirs: .\n"
      "  ghc-options: " + " ".join(FLAGS) + "\n  build-depends: base, bytestring, containers\n  default-language: Haskell2010\n", encoding="utf-8")
    env = {**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    proc = run([cabal, "build", "lib:w281s9b", f"--builddir={work / 'cabal-dist'}"], src, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
class WasmGcCorruptCodeTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281s9b-"); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work)
        proc = run([str(cls.bin)], cls.work); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_subtype_tail_and_call_dispatch(self) -> None:
        o = self.out
        self.assertEqual(o["tail-subtype"], "Right|Right|Right")  # was Left pre-fix; wasmtime accepts
        self.assertEqual(o["rcallref-subtype"], "Right|Right|Right")
        self.assertIn("writer: call function index out of range: 99", o["call-oob"])  # was Right pre-fix
        self.assertIn("writer: return_call function index out of range: 99", o["retcall-oob"])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_valid_shapes(self) -> None:
        o = self.out
        for k in ("tail-ok", "br-ok"): self.assertEqual(o[k], "Right|Right|Right", k)
        self.assertEqual(o["header-only"], "Right"); self.assertEqual(o["bytes-valid"], "Right")
        self.assertEqual(o["determinism"], "True")
    def test_3_negative_mismatches_depths_and_corrupt_code(self) -> None:
        o = self.out
        cases = [("tail-super", "return_call signature mismatch"), ("tail-arity", "return_call signature mismatch"),
                 ("rcallref-mismatch", "return_call_ref signature mismatch"), ("rcallref-badtype", "type is not a function type"),
                 ("br-top", "unknown label 0"), ("br-inblock", "br label out of range: 1"),
                 ("brif-deep", "br_if label out of range: 2"), ("brtable-bad", "br_table label out of range: 1"),
                 ("br-dead", "unknown label 5"), ("bytes-trunc-entry", "code entry exceeds section"),
                 ("bytes-size-inflated", "code entry size mismatch"), ("bytes-br-depth", "unknown label 1"),
                 ("bytes-tail-mismatch", "return_call signature mismatch"), ("trunc0", "verify-wasmgc:"),
                 ("trunc9", "verify-wasmgc:"), ("trunc-last", "verify-wasmgc:")]
        for key, needle in cases:
            self.assertTrue(o[key].startswith("Left "), key); self.assertIn(needle, o[key], key)
        for key in ("bytes-missing-end", "bytes-count-many"):
            self.assertTrue(o[key].startswith("Left "), key)
if __name__ == "__main__":
    unittest.main()
