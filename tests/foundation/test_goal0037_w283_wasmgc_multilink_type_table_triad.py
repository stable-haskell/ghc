#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w283-s9c: multi-module GC type-table hardening triad.
Regression: canonicalizeModule returned Right for cyclic inter-group
field refs, dangling heap indices and cyclic supertypes; the linker
emitted unchecked bytes. Positive (+): mutual rec-group types and a
two-module link canonicalise, verify, and wasmtime-compile.
Negative (-): cycles/dangling/forward-supertype and bad LEB128
refuse; linker refuses unknown entries and duplicate tops."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"
BIN = ROOT / ".build/w283-s9c/harness"
HARNESS = r'''
module Main (main) where
import Data.Word (Word32)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import MstgAst
import WasmGcAst
import WasmGcBinaryWriter
import WasmGcMultiLinker (linkWasmModules, mergeMstgModules)
import WasmGcVerifier
fld :: ValType -> Bool -> FieldType; fld v m = FieldType m (ST_Val v)
refT :: Word32 -> ValType; refT i = VT_Ref (RefType True (HT_Var i))
grp1 :: SubType -> RecGroup; grp1 s = RecGroup [s]
struct1 :: ValType -> SubType; struct1 v = SubType True [] (CT_Struct [fld v False])
mkM :: [RecGroup] -> WasmModule; mkM gs = WasmModule gs [] [] [] [] Nothing [] [] []
cycMod, dangMod, recMod, supCyc, supFwd :: WasmModule
cycMod = mkM [grp1 (struct1 (refT 1)), grp1 (struct1 (refT 0))]
dangMod = mkM [grp1 (struct1 (refT 9))]
recMod = mkM [RecGroup [struct1 (refT 1), struct1 (refT 0)]]
supCyc = mkM [RecGroup [SubType False [1] (CT_Struct [fld VT_I32 False]), SubType False [0] (CT_Struct [fld VT_I32 False])]]
supFwd = mkM [grp1 (SubType False [1] (CT_Struct [fld VT_I32 False])), grp1 (struct1 VT_I32)]
vtag :: Either String WasmModuleSummary -> String
vtag (Left e) = "Left " ++ e; vtag (Right _) = "Right ok"
wtag :: Either String a -> String
wtag (Left e) = "Left " ++ e; wtag (Right _) = "Right ok"
vid :: MstgIdent; vid = MstgIdent (Just "u") (Just "M") "" "" Nothing Nothing
binder :: String -> MstgBinder; binder n = MstgBinder (vid {miName = n}) [] (Just True)
mkMod :: String -> String -> [MstgBind] -> MstgModule
mkMod unit name binds = MstgModule { mstgUnit = unit, mstgName = name, mstgTarget = "wasmgc", mstgJstgVersion = mstgVersion, mstgHeader = [], mstgAdvisory = [], mstgDataCons = [], mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False binds] }
clos :: MstgExpr -> MstgRhs; clos body = MClosure "u" "" [] [] body Nothing Nothing
libMod, appMod :: MstgModule
libMod = mkMod "lib" "Lib" [MstgBind (binder "helper") (clos (MLit (NumberLit "int" "41")))]
appMod = mkMod "app" "App" [MstgBind (binder "main") (clos (MLit (NumberLit "int" "42")))]
main :: IO (); main = do
  args <- getArgs
  case args of
    (p:_) -> BS.readFile p >>= \bs -> putStrLn ("bytes=" ++ vtag (verifyWasmGcBytes bs))
    [] -> do
      mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v))
        [ ("canon-cyc", wtag (canonicalizeModule cycMod)), ("canon-dang", wtag (canonicalizeModule dangMod)), ("canon-supcyc", wtag (canonicalizeModule supCyc)), ("canon-rec", wtag (canonicalizeModule recMod))
        , ("det-cyc", wtag (writeWasmDeterministic cycMod)), ("verify-rec", vtag (verifyWasmModule recMod)), ("verify-supfwd", vtag (verifyWasmModule supFwd)), ("verify-cyc", vtag (verifyWasmModule cycMod))
        , ("link-unknown", wtag (linkWasmModules [libMod, appMod] (binderIdent (binder "nope")))), ("merge-duptop", wtag (mergeMstgModules [libMod, libMod])) ]
      case linkWasmModules [libMod, appMod] (binderIdent (binder "main")) of
        Left e -> putStrLn ("link-bytes=Left " ++ e)
        Right bs -> do BS.writeFile "linked.wasm" bs
                       putStrLn ("link-bytes=Right verify=" ++ vtag (verifyWasmGcBytes bs))
      BS.writeFile "cyc.wasm" (writeWasm cycMod)
      case writeWasmDeterministic recMod of
        Left e -> putStrLn ("rec-bytes=Left " ++ e)
        Right bs -> do BS.writeFile "rec.wasm" bs
                       putStrLn ("rec-bytes=Right verify=" ++ vtag (verifyWasmGcBytes bs))
'''
def run(cmd, cwd):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=900)
def build(work):
    ghc = shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [W / n for n in ("WasmGcBinaryWriter.hs", "WasmGcMultiLinker.hs", "WasmGcVerifier.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True); src = work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers directory filepath process unix array".split() for x in ("-package", p)]; incs = [f"-i{ROOT/'native-hs'/d}" for d in ("wasmgc", "mstg", "jstg")]
    flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    proc = run([ghc, "--make", "-O0", *flags, "-hide-all-packages", *pkgs, *incs, "-o", str(BIN), "-outputdir", str(work / "obj"), str(src)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
def wasmtime():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    hits = sorted(Path("/nix/store").glob("*wasmtime*/bin/wasmtime")); return str(hits[0]) if hits else None
def uleb(n):
    b = bytearray()
    while True:
        x, n = n & 0x7F, n >> 7; b.append(x | 0x80 if n else x)
        if not n: return bytes(b)
def sec(i, p): return bytes([i]) + uleb(len(p)) + p
H = b"\x00asm\x01\x00\x00\x00"; FUNC = b"\x60\x00\x00"; ST1 = b"\x5f\x01\x7f\x01"
def mod(types):
    body = b"\x00\x0b"
    return H + sec(1, uleb(len(types)) + b"".join(types)) + sec(3, b"\x01\x00") + sec(10, uleb(1) + uleb(len(body)) + body)
class W283Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w283-s9c-"); cls.work = Path(cls.tmp.name); cls.bin = build(cls.work)
        proc = run([str(cls.bin)], cls.work); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def verify_bytes(self, data):
        p = self.work / "case.wasm"; p.write_bytes(data)
        r = run([str(self.bin), str(p)], self.work); self.assertEqual(r.returncode, 0, r.stderr[-500:])
        return dict(kv.split("=", 1) for kv in r.stdout.splitlines() if "=" in kv)["bytes"]
    def test_1_regression_canonicalise_refuses_bad_type_tables(self):
        o = self.out
        for key, needle in (("canon-cyc", "type reference to later rec group"), ("canon-dang", "type index out of range"), ("canon-supcyc", "supertype index must precede subtype"), ("det-cyc", "type reference to later rec group")):
            self.assertIn(needle, o[key], key)
        for f, needles in (("WasmGcBinaryWriter.hs", ("checkCanonTypeRefs", "type reference to later rec group")),
                           ("WasmGcVerifier.hs", ("supertype type reference to later rec group", "Note [W283 supertype rec-group scope]")),
                           ("WasmGcMultiLinker.hs", ("linked bytes failed verification", "verifyPhase2Bytes"))):
            src = (W / f).read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_rec_group_and_linked_module_runnable(self):
        o = self.out
        self.assertTrue(o["canon-rec"].startswith("Right"), o)
        self.assertTrue(o["verify-rec"].startswith("Right"), o)
        self.assertTrue(o["link-bytes"].startswith("Right verify=Right ok"), o["link-bytes"])
        wt = wasmtime()
        if wt:
            for name in ("linked.wasm", "rec.wasm"):
                r = run([wt, "compile", str(self.work / name), "-o", str(self.work / (name + ".cwasm"))], self.work)
                self.assertEqual(r.returncode, 0, (name, r.stdout, r.stderr))
    def test_3_negative_cycles_leb_and_linker_refusals(self):
        o = self.out
        for key, needle in (("verify-cyc", "heap type reference to later rec group"), ("verify-supfwd", "supertype type reference to later rec group"), ("link-unknown", "unknown entry or reference"), ("merge-duptop", "duplicate top-level definition")):
            self.assertIn(needle, o[key], key)
        self.assertTrue(self.verify_bytes(H + b"\x01\x81\x00\x00").startswith("Left verify-wasmgc: leb128: non-canonical"))
        self.assertIn("non-canonical", self.verify_bytes(mod([FUNC, b"\x50\x81\x00\x01" + ST1])))
        self.assertIn("truncated", self.verify_bytes(mod([FUNC, b"\x50\x01\x80"])))
        self.assertIn("must precede", self.verify_bytes(mod([FUNC, b"\x50\x01\x01" + ST1])))
        wt = wasmtime()
        if wt:
            r = run([wt, "compile", str(self.work / "cyc.wasm"), "-o", str(self.work / "cyc.cwasm")], self.work)
            self.assertNotEqual(r.returncode, 0, (r.stdout, r.stderr))
if __name__ == "__main__":
    unittest.main()
