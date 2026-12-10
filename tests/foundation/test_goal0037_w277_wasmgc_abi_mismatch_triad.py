#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277-s6d: WasmGC ABI import verifier fails closed.
Regression: duplicate imports with incompatible signatures, dangling
locals, non-null empty-heap refs and corrupt name subsections were
accepted by WasmGcVerifier before. Positive (+): valid module/imports
verify. Negative (-): AbiImport signature-table, ref-bound and
custom-section corruption refuse fail-closed."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w277-s6d"; WASMGC = ROOT / "native-hs/wasmgc"
def tool(name, pat):
    if shutil.which(name): return shutil.which(name)
    hits = sorted(glob.glob(pat))
    assert hits, f"{name} not found"; return hits[0]
def run(cmd, timeout=900, env=None, cwd=None):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout, env=env or os.environ.copy(), cwd=cwd)
MAIN = r'''
module Main where
import Data.Char (ord)
import Data.Word (Word8, Word32)
import qualified Data.ByteString as BS
import WasmGcAbiImport
import WasmGcAst
import WasmGcVerifier (verifyWasmGcBytes)
hdr :: [Word8]; hdr = [0,97,115,109,1,0,0,0]
sec :: Word8 -> [Word8] -> [Word8]
sec i p = i : fromIntegral (length p) : p
nm :: String -> [Word8]
nm s = fromIntegral (length s) : map (fromIntegral . ord) s
ty1 :: [Word8]; ty1 = sec 1 [1,0x60,0,0]
fn1 :: [Word8]; fn1 = sec 3 [1,0]
cd1 :: [Word8]; cd1 = sec 10 [1,2,0,0x0B]
showE :: Either String a -> String
showE (Right _) = "OK"; showE (Left e) = "REFUSED: " ++ e
putE :: String -> Either String a -> IO ()
putE n e = putStrLn (n ++ ": " ++ showE e)
vfy :: String -> [Word8] -> IO ()
vfy n b = putStrLn (n ++ ": " ++ showE (verifyWasmGcBytes (BS.pack b)))
validB, dupImpB, dupSameB, dangB, nnB, dupNmB, dupSubB, crossB :: [Word8]
validB = hdr ++ ty1 ++ fn1 ++ cd1 ++ sec 0 (nm "name" ++ [1,4,1,0,1,102])
dupImpB = hdr ++ sec 1 [2,0x60,0,0,0x60,1,0x7F,0] ++ sec 2 (2 : nm "m" ++ nm "f" ++ [0,0] ++ nm "m" ++ nm "f" ++ [0,1])
dupSameB = hdr ++ sec 1 [2,0x60,0,0,0x60,1,0x7F,0] ++ sec 2 (2 : nm "m" ++ nm "f" ++ [0,0] ++ nm "m" ++ nm "f" ++ [0,0])
dangB = hdr ++ ty1 ++ fn1 ++ sec 10 [1,5,1,1,0x63,9,0x0B]
nnB = hdr ++ sec 1 [1,0x60,1,0x64,0x73,0]
dupNmB = hdr ++ ty1 ++ fn1 ++ cd1 ++ sec 0 (nm "name" ++ [1,7,2,0,1,97,0,1,98])
dupSubB = hdr ++ ty1 ++ fn1 ++ cd1 ++ sec 0 (nm "name" ++ [1,4,1,0,1,97] ++ [1,4,1,0,1,98])
crossB = hdr ++ ty1 ++ fn1 ++ cd1 ++ sec 0 (nm "name" ++ [1,2,1,0,1,102])
fdSig, otherSig :: FuncType
fdSig = FuncType [VT_I32,VT_I32,VT_I32,VT_I32] [VT_I32]
otherSig = FuncType [] []
impFD :: Word32 -> AbiImport
impFD i = AbiImport wasiP1Module "fd_write" (DescFunc i)
nnRef :: RefType; nnRef = RefType False HT_NoFunc
main :: IO ()
main = do
  vfy "valid" validB; vfy "dup-same" dupSameB
  vfy "dup-incompat" dupImpB; vfy "dangling-local" dangB
  vfy "nonnull-nofunc" nnB; vfy "dup-names" dupNmB
  vfy "dup-subsection" dupSubB; vfy "crossing-entry" crossB
  putE "abi-valid" (checkImportSigs [fdSig,otherSig] [impFD 0, AbiImport "m" "g" (DescGlobal VT_I32 False)])
  putE "abi-tidx-oob" (checkImportSigs [fdSig] [impFD 9])
  putE "abi-dup-incompat" (checkImportSigs [fdSig,otherSig] [impFD 0, impFD 1])
  putE "abi-global-nonnull" (checkImportSigs [fdSig] [AbiImport "m" "g" (DescGlobal (VT_Ref nnRef) False)])
  putE "abi-decode-nonnull" (decodeImportSection (encodeImportSection [AbiImport "m" "g" (DescGlobal (VT_Ref nnRef) False)]) :: Either String [AbiImport])
  putE "abi-custom-good" (if deserializeSections (BS.pack [0,5,4,110,97,109,101,2,1,0]) == Right [(0,[4,110,97,109,101]),(2,[0])] then Right () else Left "mismatch")
  putE "abi-custom-corrupt" (deserializeSections (BS.pack [0,3,9,97,98]) :: Either String [(Word8,[Word8])])
  putE "abi-order" (deserializeSections (BS.pack [7,1,9,2,1,8]) :: Either String [(Word8,[Word8])])
  putE "abi-roundtrip" (if decodeImportSection (encodeImportSection [impFD 0]) == Right [impFD 0] then Right () else Left "mismatch")
'''
def build(cabal):
    proj = BUILD / "proj"; src = proj / "src"; src.mkdir(parents=True, exist_ok=True); (src / "Main.hs").write_text(MAIN)
    opts = "-Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates"
    (proj / "w277.cabal").write_text(
        "cabal-version: 3.0\nname: w277\nversion: 0.1.0.0\nbuild-type: Simple\n"
        f"library\n  default-language: Haskell2010\n  hs-source-dirs: {WASMGC}\n  exposed-modules: WasmGcVerifier, WasmGcAbiImport, WasmGcAst, WasmGcLeb128\n"
        f"  build-depends: base, bytestring, containers\n  ghc-options: {opts}\n"
        f"executable w277check\n  default-language: Haskell2010\n  main-is: Main.hs\n  hs-source-dirs: {src}\n"
        f"  build-depends: base, bytestring, w277\n  ghc-options: {opts}\n")
    (proj / "cabal.project").write_text("packages: .\n")
    env = os.environ.copy(); env.setdefault("CABAL_JOBS", "2"); env.setdefault("GHC_NUM_THREADS", "2")
    r = run([cabal, "build", "exe:w277check", "--offline"], 1800, env, cwd=str(proj))
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    hits = sorted(proj.glob("dist-newstyle/**/w277check"), key=lambda p: p.stat().st_mtime)
    assert hits, "cabal build produced no executable"; return str(hits[-1])
class W277WasmGcAbiMismatchTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cabal = tool("cabal", "/nix/store/*cabal-install-3.17*/bin/cabal")
        cls.out = run([build(cabal)], 300).stdout
    def test_regression_corrupt_modules_refused(self):
        for case, needle in [("dup-incompat", "incompatible import signature"), ("dangling-local", "heap type index out of range"), ("nonnull-nofunc", "non-null reference to empty heap type"), ("dup-names", "not strictly increasing"), ("dup-subsection", "duplicate function names subsection"), ("crossing-entry", "REFUSED")]:
            self.assertIn(f"{case}: ", self.out); self.assertIn(needle, self.out.split(f"{case}: ")[1].splitlines()[0], case)
        self.assertIn("incompatible import signature", (WASMGC / "WasmGcVerifier.hs").read_text())
        self.assertIn("corrupt custom section", (WASMGC / "WasmGcAbiImport.hs").read_text())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_valid_module_and_imports(self):
        self.assertIn("valid: OK", self.out); self.assertIn("dup-same: OK", self.out)
        self.assertIn("abi-valid: OK", self.out); self.assertIn("abi-roundtrip: OK", self.out); self.assertIn("abi-custom-good: OK", self.out)
    def test_negative_abi_imports_refused(self):
        for case, needle in [("abi-tidx-oob", "out of range"), ("abi-dup-incompat", "incompatible import signature"), ("abi-global-nonnull", "non-null reference to empty heap type"), ("abi-decode-nonnull", "non-null reference to empty heap type"), ("abi-custom-corrupt", "corrupt custom section"), ("abi-order", "sections out of order")]:
            self.assertIn(needle, self.out.split(f"{case}: ")[1].splitlines()[0], case)
if __name__ == "__main__":
    unittest.main()
