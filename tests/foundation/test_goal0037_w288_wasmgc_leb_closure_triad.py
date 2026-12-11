#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w288-g12 triad: canonical LEB128 + GC struct field layout in
WasmGcAst/WasmGcLeb128/WasmGcClosureLayout.
Regression: vec/name framing used permissive decodeU32 (non-canonical lengths
and truncated payloads accepted); no struct field-count/subtype layout gate;
closure census ignored try_table bodies and catch labels escaped checks.
Positive (+): boundary u32/s32/s64/s33 round-trips, vec/name round-trips
(Java-independent ULEB128 cross-check), signed widths, valid layouts pass,
try_table sites counted. Negative (-): overlong/truncated/overflow varints,
bad lengths, invalid UTF-8 names, self/multi supertypes, oversize structs,
drifted closure heads/edges, out-of-range catch labels refuse fail-closed.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
WG = ROOT / "native-hs/wasmgc"
BIN = ROOT / ".build/w288-g12/harness"; OBJ = ROOT / ".build/w288-g12/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import Data.Int (Int32)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure); import System.IO (hPutStrLn, stderr)
import WasmGcAst
import WasmGcLeb128
import WasmGcClosureLayout
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
check :: String -> Bool -> IO (); check n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
isL :: Either a b -> Bool; isL (Left _) = True; isL _ = False
isR :: Either a b -> Bool; isR (Right _) = True; isR _ = False
pk :: [Word8] -> BS.ByteString; pk = BS.pack
goodLay :: ClosureLayout; goodLay = ClosureLayout 1 3 [ClosureDesc 0 CK_Fun 2 [], ClosureDesc 1 CK_Thunk 1 [0], ClosureDesc 2 CK_Con 3 [0]] 0 0 0 []
withDesc :: Word32 -> ClosureDesc -> ClosureLayout -> ClosureLayout; withDesc i d lay = lay { clDescs = [if cdIndex x == i then d else x | x <- clDescs lay] }
i32f :: FieldType; i32f = FieldType False (ST_Val VT_I32)
structSub :: [Word32] -> SubType; structSub supers = SubType True supers (CT_Struct [i32f])
baseMod :: WasmModule; baseMod = WasmModule [] [] [] [] [] Nothing [] [] []
tryBody :: [Instr]; tryBody = [I_StructNew 0, I_Call 0, I_ReturnCall 0]
tryMod :: Word32 -> WasmModule; tryMod lab = baseMod { wmTypes = [RecGroup [structSub []]], wmFuncs = [WasmFunc 0 [] [I_Block BT_Empty [I_TryTable BT_Empty [CatchAll lab] [I_BrOnCast 0 (RefType True (HT_Var 0)) (RefType True (HT_Var 0)), I_StructGet 0 0]]] "f"] }
main :: IO (); main = do
  mapM_ (\v -> check ("u32-rt-" ++ show v) (decodeU32Canonical (pk (encodeU32 v)) 0 == Right (v, length (encodeU32 v)))) ([0,127,128,16383,16384,268435455,4294967295] :: [Word32])
  mapM_ (\v -> check ("s32-rt-" ++ show v) (decodeS32Canonical (pk (encodeS32 v)) 0 == Right (v, lebByteLengthS32 v))) ([0,63,64,-64,-65,2147483647,-2147483648] :: [Int32])
  check "s64-width" (lebByteLengthS64 (-1) == 1 && lebByteLengthS64 4611686018427387904 == 10)
  check "s33-width" (lebByteLengthS33 (-4294967296) == 5 && decodeS33Canonical (pk (encodeS33 (-4294967296))) 0 == Right (-4294967296, 5) && decodeS33Canonical (pk (encodeS33 4294967295)) 0 == Right (4294967295, 5))
  check "vec-rt" (decodeVecCanonical (pk (encodeVec [1,2,3,250])) 0 == Right ([1,2,3,250], 5))
  check "name-rt" (decodeNameCanonical (pk (encodeName "h\233llo")) 0 == Right ("h\233llo", 7))
  check "layout-ok" (isR (checkCanonicalLayout goodLay))
  check "subtype-ok" (checkSubTypeLayout 2 (structSub [0]) == Right ())
  check "module-layout-ok" (isR (checkModuleFieldLayout (tryMod 0)))
  check "trytable-census" (censusPacked [I_TryTable BT_Empty [] tryBody] == (1,0,1,1,0))
  case dispatchCensus (tryMod 0) of Right dc -> check "trytable-dispatch" (dcBrOnCast dc == 1 && dcStructGet dc == 1); Left e -> failWith e
  check "neg-u32-overlong" (isL (decodeU32Canonical (pk [0x80,0x00]) 0))
  check "neg-u32-trunc" (isL (decodeU32Canonical (pk [0x80]) 0) && isL (decodeU32Canonical (pk [1]) (-1)))
  check "neg-u32-overflow" (isL (decodeU32Canonical (pk [0xFF,0xFF,0xFF,0xFF,0x10]) 0))
  check "neg-s32-overlong" (isL (decodeS32Canonical (pk [0xFF,0x7F]) 0))
  check "neg-s33-overflow" (isL (decodeS33Canonical (pk [0x80,0x80,0x80,0x80,0x10]) 0))
  check "neg-vec-trunc" (isL (decodeVecCanonical (pk (encodeU32 5 ++ [1,2])) 0))
  check "neg-vec-noncanon" (isL (decodeVecCanonical (pk [0x83,0x00,1,2,3]) 0))
  check "neg-name-overlong" (isL (decodeNameCanonical (pk [2,0xC0,0x80]) 0))
  check "neg-name-surrogate" (isL (decodeNameCanonical (pk [3,0xED,0xA0,0x80]) 0))
  check "neg-name-truncseq" (isL (decodeNameCanonical (pk [2,0xE2,0x82]) 0))
  check "neg-name-stray" (isL (decodeNameCanonical (pk [1,0x80]) 0))
  check "neg-name-toobig" (isL (decodeNameCanonical (pk [4,0xF4,0x90,0x80,0x80]) 0))
  check "neg-self-super" (isL (checkSubTypeLayout 2 (structSub [2])))
  check "neg-multi-super" (isL (checkSubTypeLayout 2 (structSub [0,1])))
  check "neg-struct-fields" (isL (checkStructFields (replicate (maxStructFields + 1) i32f)))
  check "neg-head-fun" (isL (checkCanonicalLayout (withDesc 0 (ClosureDesc 0 CK_Con 2 []) goodLay)))
  check "neg-head-thunk" (isL (checkCanonicalLayout (withDesc 1 (ClosureDesc 1 CK_Con 1 [0]) goodLay)))
  check "neg-super-forward" (isL (checkCanonicalLayout (withDesc 1 (ClosureDesc 1 CK_Thunk 1 [1]) goodLay)))
  check "neg-super-dup" (isL (checkCanonicalLayout (withDesc 2 (ClosureDesc 2 CK_Con 3 [0,0]) goodLay)))
  check "neg-catch-label" (isL (dispatchCensus (tryMod 9)))
  BS.writeFile "vec.bin" (pk (encodeVec [10,20,30,40,50]))
  putStrLn "ALL-OK"
'''
JAVA = r'''
import java.nio.file.*; import java.io.*;
public class LebCheck { public static void main(String[] a) throws Exception {
  byte[] b = Files.readAllBytes(Path.of(a[0])); long v = 0; int s = 0, i = 0;
  while (true) { int x = b[i++] & 0xFF; v |= (long)(x & 0x7F) << s; s += 7; if ((x & 0x80) == 0) break; }
  System.out.println(v + " " + i + " " + (b.length - i)); } }
'''
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not found"
    owned = [WG / n for n in ("WasmGcAst.hs", "WasmGcLeb128.hs", "WasmGcClosureLayout.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc", "ghcd")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath") for x in ("-package", p)]
    env = dict(os.environ); iconv = sorted(glob.glob("/nix/store/*-libiconv-115.100.1/lib"))
    if iconv: env["LIBRARY_PATH"] = iconv[0] + os.pathsep + env.get("LIBRARY_PATH", "")
    r = subprocess.run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-threaded", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], capture_output=True, timeout=3600, env=env)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class W288LebClosureTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build()
        with tempfile.TemporaryDirectory() as td:
            jsrc = Path(td) / "LebCheck.java"; jsrc.write_text(JAVA, encoding="utf-8")
            cls.jdir = cached_javac([jsrc], cache_root=ROOT / ".build/w288-g12/javacache")
            r = subprocess.run([str(BIN)], cwd=td, capture_output=True, timeout=300); assert r.returncode == 0, r.stderr[-2000:]
            cls.out = r.stdout.decode()
            j = subprocess.run(["java", "-cp", str(cls.jdir), "LebCheck", str(Path(td) / "vec.bin")], capture_output=True, timeout=120)
            cls.java_out = j.stdout.decode().strip()
    def test_positive_canonical_roundtrips(self):
        for m in ("vec-rt", "name-rt", "s64-width", "s33-width", "layout-ok", "subtype-ok", "module-layout-ok", "trytable-census", "trytable-dispatch", "ALL-OK"):
            self.assertIn(m if m == "ALL-OK" else "OK " + m, self.out)
        self.assertTrue(self.out.count("OK u32-rt-") == 7 and self.out.count("OK s32-rt-") == 7, self.out)
        self.assertEqual(self.java_out, "5 1 5")
    def test_regression_wiring_present(self):
        for f, needles in ((WG / "WasmGcLeb128.hs", ("decodeVecCanonical", "decodeNameCanonical", "lebByteLengthS32")), (WG / "WasmGcAst.hs", ("maxStructFields", "checkStructFields", "checkSubTypeLayout")), (WG / "WasmGcClosureLayout.hs", ("checkCanonicalLayout", "checkModuleFieldLayout", "I_TryTable"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_malformed_refused(self):
        for m in ("neg-u32-overlong", "neg-u32-trunc", "neg-u32-overflow", "neg-s32-overlong", "neg-s33-overflow", "neg-vec-trunc", "neg-vec-noncanon", "neg-name-overlong", "neg-name-surrogate", "neg-name-truncseq", "neg-name-stray", "neg-name-toobig", "neg-self-super", "neg-multi-super", "neg-struct-fields", "neg-head-fun", "neg-head-thunk", "neg-super-forward", "neg-super-dup", "neg-catch-label"):
            self.assertIn("OK " + m, self.out)
if __name__ == "__main__": unittest.main()
