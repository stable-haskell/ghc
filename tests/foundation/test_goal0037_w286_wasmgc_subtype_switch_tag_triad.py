#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w286-g06: WasmGC subtyping / br_table-switch / tag gates.
Regression: verifier accepted br_on_cast into an i32 label and typed
the fallthrough at the narrowed target, refused a catch delivering a
subtype payload to a supertype handler, and the writer gate emitted
bad tag types and widening casts. Positive: valid br_on_cast, catch
subtype delivery and an MSTG compile verify and wasmtime-compile.
Negative: label/fallthrough/catch mismatches refuse in the verifier;
struct/resultful tag types and widening casts refuse in the writer."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"; BIN = ROOT / ".build/w286-g06/harness"
HARNESS = r'''
module Main (main) where
import Data.Word (Word32)
import qualified Data.ByteString as BS
import MstgAst (wasmGcProfile)
import MstgToWasmGc (compileModule)
import WasmGcAst
import WasmGcBinaryWriter (checkDispatchBounds, writeWasm, writeWasmEither)
import WasmGcPrograms (canonicalPrograms, wpEntry, wpModule, wpName)
import WasmGcVerifier (verifyWasmModule, verifyWasmGcBytes)
fld :: ValType -> Bool -> FieldType; fld v m = FieldType m (ST_Val v)
rp, rc :: RefType; rp = RefType True (HT_Var 0); rc = RefType True (HT_Var 1)
rpT :: ValType; rpT = VT_Ref rp
grp :: SubType -> RecGroup; grp s = RecGroup [s]
types :: [RecGroup]
types = [ grp (SubType False [] (CT_Struct [fld VT_I32 False]))
        , grp (SubType True [0] (CT_Struct [fld VT_I32 False, fld VT_I64 False]))
        , grp (SubType True [] (CT_Func (FuncType [rpT] [rpT])))
        , grp (SubType True [] (CT_Func (FuncType [rpT] [VT_I32])))
        , grp (SubType True [] (CT_Func (FuncType [VT_Ref rc] [])))
        , grp (SubType True [] (CT_Func (FuncType [] [rpT])))
        , grp (SubType True [] (CT_Func (FuncType [VT_I64] [])))
        , grp (SubType True [] (CT_Func (FuncType [] [VT_I32]))) ]
mk :: Word32 -> [Instr] -> [WasmTag] -> WasmModule
mk ti body tags = WasmModule types [] [WasmFunc ti [] body "f"] [] [] Nothing [] [] tags
bocBadLabel, bocFallBad, bocGood, catchGood, catchBad, widenMod :: WasmModule
bocBadLabel = mk 3 [I_Block (BT_Val VT_I32) [I_LocalGet 0, I_BrOnCast 0 rp rc, I_Drop, I_I32Const 7]] []
bocFallBad = mk 2 [I_Block (BT_Val rpT) [I_LocalGet 0, I_BrOnCast 0 rp rc, I_StructGet 1 1, I_Drop, I_LocalGet 0]] []
bocGood = mk 2 [I_Block (BT_Val rpT) [I_LocalGet 0, I_BrOnCast 0 rp rc, I_Drop, I_RefNull (HT_Var 0)]] []
catchGood = mk 5 [I_Block (BT_Val rpT) [I_TryTable (BT_Val rpT) [CatchTag 0 0] [I_RefNull (HT_Var 1), I_Throw 0, I_RefNull (HT_Var 0)]]] [WasmTag 4]
catchBad = mk 7 [I_Block (BT_Val VT_I32) [I_TryTable (BT_Val VT_I32) [CatchTag 0 0] [I_I64Const 3, I_Throw 0, I_I32Const 0]]] [WasmTag 6]
widenMod = mk 2 [I_Block BT_Empty [I_RefNull (HT_Var 0), I_BrOnCast 0 rc rp, I_Drop]] []
vtag :: Either String a -> String; vtag (Left e) = "Left " ++ e; vtag (Right _) = "Right ok"
main :: IO (); main = do
  mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v))
    [ ("verify-badlabel", vtag (verifyWasmModule bocBadLabel)), ("verify-fallbad", vtag (verifyWasmModule bocFallBad))
    , ("verify-bocgood", vtag (verifyWasmModule bocGood)), ("verify-catchgood", vtag (verifyWasmModule catchGood))
    , ("verify-catchbad", vtag (verifyWasmModule catchBad)), ("writer-structtag", vtag (checkDispatchBounds (mk 2 [] [WasmTag 0])))
    , ("writer-resulttag", vtag (checkDispatchBounds (mk 2 [] [WasmTag 2]))), ("writer-widen", vtag (checkDispatchBounds widenMod))
    , ("either-badlabel", vtag (writeWasmEither bocBadLabel)), ("either-catchgood", vtag (writeWasmEither catchGood)) ]
  BS.writeFile "badlabel.wasm" (writeWasm bocBadLabel)
  BS.writeFile "bocgood.wasm" (writeWasm bocGood)
  BS.writeFile "catchgood.wasm" (writeWasm catchGood)
  case [p | p <- canonicalPrograms, wpName p == "adtTreeSum"] of
    (prog : _) -> case compileModule wasmGcProfile (wpModule prog) (wpEntry prog) of
      Left e -> putStrLn ("mstg=Left " ++ e)
      Right wm -> do BS.writeFile "mstg.wasm" (writeWasm wm)
                     putStrLn ("mstg=Right verify=" ++ vtag (verifyWasmModule wm) ++ " bytes=" ++ vtag (verifyWasmGcBytes (writeWasm wm)))
    [] -> putStrLn "mstg=Left no-program"
'''
def run(cmd, cwd, timeout=900):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc():
    for cand in sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc")) + [shutil.which("ghc")]:
        if cand and Path(cand).is_file() and "9.14" in run([str(cand), "--version"], ROOT, 60).stdout: return str(cand)
    raise AssertionError("pinned GHC 9.14 not found")
def build(work):
    owned = [W / n for n in ("MstgToWasmGc.hs", "WasmGcBinaryWriter.hs", "WasmGcVerifier.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True); src = work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers directory filepath process unix array".split() for x in ("-package", p)]
    incs = [f"-i{ROOT/'native-hs'/d}" for d in ("wasmgc", "mstg", "jstg", "clr", "codegen", "llvm", "declscc", "driver", "plan", "native-cli", "frontend-tools", "ghcd")]
    flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    proc = run([pinned_ghc(), "--make", "-O0", *flags, "-hide-all-packages", *pkgs, *incs, "-o", str(BIN), "-outputdir", str(work / "obj"), str(src)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
def wasmtime():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    hits = sorted(Path("/nix/store").glob("*wasmtime*/bin/wasmtime")); return str(hits[0]) if hits else None
class W286Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w286-g06-"); cls.work = Path(cls.tmp.name); cls.bin = build(cls.work)
        proc = run([str(cls.bin)], cls.work); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def test_1_regression_br_on_cast_label_and_fallthrough(self):
        o = self.out
        self.assertIn("br_on_cast label type mismatch", o["verify-badlabel"])
        self.assertIn("reference type mismatch", o["verify-fallbad"])
        self.assertIn("br_on_cast label type mismatch", o["either-badlabel"])
        for f, needles in (("WasmGcVerifier.hs", ("W286 br_on_cast label and fallthrough types", "W286 try_table catch subtype delivery")),
                           ("WasmGcBinaryWriter.hs", ("W286 tag types and br_on_cast narrowing in the writer", "checkNarrow")),
                           ("MstgToWasmGc.hs", ("W286 declared-supertype heap subtyping in WasmGC", "conSuperOf"))):
            src = (W / f).read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        wt = wasmtime()
        if wt:
            r = run([wt, "compile", str(self.work / "badlabel.wasm"), "-o", str(self.work / "bad.cwasm")], self.work, 300)
            self.assertNotEqual(r.returncode, 0, (r.stdout, r.stderr))
    def test_2_positive_valid_switch_catch_and_mstg_compile(self):
        o = self.out
        for key in ("verify-bocgood", "verify-catchgood", "either-catchgood"):
            self.assertTrue(o[key].startswith("Right"), (key, o))
        self.assertTrue(o["mstg"].startswith("Right verify=Right ok bytes=Right ok"), o["mstg"])
        wt = wasmtime()
        if wt:
            for name in ("bocgood.wasm", "catchgood.wasm", "mstg.wasm"):
                r = run([wt, "compile", str(self.work / name), "-o", str(self.work / (name + ".cwasm"))], self.work, 300)
                self.assertEqual(r.returncode, 0, (name, r.stdout, r.stderr))
    def test_3_negative_catch_and_writer_gates(self):
        o = self.out
        self.assertIn("catch label type mismatch", o["verify-catchbad"])
        self.assertIn("writer: tag type is not a function type", o["writer-structtag"])
        self.assertIn("writer: tag type must have no results", o["writer-resulttag"])
        self.assertIn("writer: br_on_cast target is not a subtype of source", o["writer-widen"])
if __name__ == "__main__":
    unittest.main()
