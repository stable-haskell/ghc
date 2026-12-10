#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277-s7c triad (INV-QUAL-007 <=145 LOC): CLR metadata signature encoding.
Regression: CilBlobSig decoders accepted non-canonical (non-minimal) compressed
integers that PeCliVerifier's canonical re-encode refuses, so GENERICINST /
MethodDefSig blobs could decode here yet fail verification downstream.
Positive (+): boundary compressed uint/int round-trip at 0x7F/0x80/0x3FFF/0x4000/
0x1FFFFFFF/5-byte ranges; generic-inst + generic method sigs round-trip; a
3-typedef (incl. fieldless middle) assembly with a MethodSpec generic call emits
deterministically and PeCliVerifier accepts it (TypeDef/MethodDef alignment).
Negative (-): non-minimal 2/4/5-byte forms, zero-count GENERICINST, GENERIC with
zero arity, truncated args, and >29-bit count/coded values all fail closed.
"""
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
BLOB = ROOT / "native-hs/clr/CilBlobSig.hs"; WRITER = ROOT / "native-hs/clr/CilDllWriter.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main (main) where
import Data.Bits (shiftL, (.|.))
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import CilAst (CallSite (..), CilAssembly (..), CilField (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), sysObject, version0000)
import CilBlobSig (TypeDefOrRef (..), decodeCompressedInt, decodeCompressedUInt, decodeMethodDefSig, decodeTypeSig, encodeCompressedInt, encodeCompressedUInt, encodeMethodDefSig, encodeTypeSig)
import CilDllWriter (writeDll)
import PeCliVerifier (DllSummary (..), verifyDll)
res :: CilTypeRef -> Either String TypeDefOrRef
res _ = Right (TDORTypeRef 7)
resBig :: CilTypeRef -> Either String TypeDefOrRef
resBig _ = Right (TDORTypeDef 0x1234)
unres :: TypeDefOrRef -> Either String CilTypeRef
unres (TDORTypeRef _) = Right (CilTypeRef (Just "mscorlib") "System" "Object")
unres (TDORTypeDef _) = Right (CilTypeRef Nothing "P" "Head")
unres (TDORTypeSpec _) = Left "spec-as-head"
isL :: Either String a -> Bool
isL (Left _) = True; isL _ = False
uBound :: [Word32]
uBound = [0, 1, 0x7F, 0x80, 0x3FFF, 0x4000, 0x1FFFFFFF, 0x20000000, 0xFFFFFFFF]
uOk :: Bool
uOk = all (\v -> case decodeCompressedUInt (encodeCompressedUInt v) of
  Right (w, []) -> w == v; _ -> False) uBound
iBound :: [Int32]
iBound = [-64, 63, -8192, 8191, -0x10000000, 0x0FFFFFFF]
iOk :: Bool
iOk = all (\v -> case encodeCompressedInt v of
  Right bs -> case decodeCompressedInt bs of
    Right (w, []) -> w == v; _ -> False
  _ -> False) iBound
iRange :: Bool
iRange = isL (encodeCompressedInt 0x10000000) && isL (encodeCompressedInt (-0x10000001))
nonCanonU :: [[Word8]]
nonCanonU = [[0x80, 0x05], [0xC0, 0, 0, 5], [0xFF, 5, 0, 0, 0]]
genTy :: CilType
genTy = TGenericInst (TClass (CilTypeRef Nothing "P" "Head")) [TInt32, TGenericInst (TValueType (CilTypeRef Nothing "P" "Head")) [TString], TMVar 0x3FFF]
genRt :: Bool
genRt = case encodeTypeSig resBig genTy of
  Right bs -> case decodeTypeSig unres bs of
    Right (back, []) -> back == genTy; _ -> False
  _ -> False
codedOf :: Word32 -> Word32
codedOf row = (row `shiftL` 2) .|. 1
genBlob :: [Word8] -> Word32 -> [Word8]
genBlob cntBytes row = [0x15, 0x12] ++ encodeCompressedUInt (codedOf row) ++ cntBytes ++ [0x08]
genNeg :: Bool
genNeg = all isL
  [ decodeTypeSig unres (genBlob [0x00] 7)
  , decodeTypeSig unres (genBlob [0x80, 0x01] 7)
  , decodeTypeSig unres ([0x15, 0x12] ++ [0x80, 0x1D] ++ [0x01, 0x08])
  , decodeTypeSig unres (genBlob [0x02] 7)
  , decodeTypeSig unres (genBlob [0xFF, 0, 0, 0, 0x20] 7)
  , decodeTypeSig unres [0x15, 0x12, 0x1D]
  , decodeTypeSig unres [0x12, 0xFF, 0, 0, 0, 0x20] ]
methRt :: Bool
methRt = case encodeMethodDefSig res True 0x3FFF (TGenericInst (TClass (CilTypeRef (Just "mscorlib") "System" "Object")) [TInt32]) [TString, TMVar 0] of
  Right bs -> case decodeMethodDefSig unres bs of
    Right (h, a, _, ps, []) -> h && a == 0x3FFF && length ps == 2; _ -> False
  _ -> False
methNeg :: Bool
methNeg = isL (decodeMethodDefSig unres [0x10, 0x00, 0x01])
  && isL (decodeMethodDefSig unres [0x00, 0x80, 0x01, 0x01, 0x08])
mkM :: String -> [CilInstr] -> CilMethod
mkM n body = CilMethod n TInt32 [] True True False True [] Nothing body Nothing False
genCall :: CallSite
genCall = CallSite (CilTypeRef (Just "mscorlib") "System" "Object") "ExtGen" False [TInt32, TString] TInt32 []
asm :: CilAssembly
asm = CilAssembly "W277Gen" version0000
  [ CilTypeDef "P" "A" True True False sysObject [CilField "fa" TInt32 True True False, CilField "fb" TString False True False] [mkM "ma" [ILdcI4 1, IRet], mkM "mb" [ILdNull, IPop, ILdcI4 2, IRet]]
  , CilTypeDef "P" "B" True True False sysObject [] [mkM "mb2" [ILdcI4 3, IRet]]
  , CilTypeDef "P" "C" True True False sysObject [CilField "fc" TInt64 False True False] [mkM "mc" [ICall genCall, IRet]] ] Nothing
e2e :: [String]
e2e = case writeDll asm of
  Left e -> ["write:LEFT:" ++ e]
  Right dll -> case verifyDll dll of
    Left e -> ["verify:LEFT:" ++ e]
    Right s -> let cnt n = lookup n (dsTableRowCounts s)
      in [ "counts:" ++ show (cnt "TypeDef", cnt "Field", cnt "MethodDef", cnt "MethodSpec", cnt "TypeSpec")
         , "parents:" ++ show (map snd (dsMethodParents s)), "specs:" ++ show (length (dsMethodSpecs s))
         , "determ:" ++ show (writeDll asm == Right dll) ]
main :: IO ()
main = mapM_ putStrLn
  ([ "u-bound:" ++ show uOk, "i-bound:" ++ show iOk, "i-range:" ++ show iRange
  , "u-noncanon:" ++ show (all (isL . decodeCompressedUInt) nonCanonU)
  , "i-noncanon:" ++ show (isL (decodeCompressedInt [0x80, 0x05]) && isL (decodeCompressedInt [0xC0, 0, 0, 5]))
  , "gen-rt:" ++ show genRt, "gen-neg:" ++ show genNeg
  , "meth-rt:" ++ show methRt, "meth-neg:" ++ show methNeg ] ++ e2e)
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w277-s7c-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        incs = [f"-i{ROOT/'native-hs/clr'}"]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base",
            "-package", "bytestring", "-package", "containers", *incs,
            "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=120)
        assert p.returncode == 0, p.stderr[-2000:]
    return dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        b, w = BLOB.read_text(), WRITER.read_text()
        self.assertIn("non-canonical", b); self.assertGreaterEqual(w.count("encodeSigCount"), 2)
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression_noncanonical(self):
        self.assertEqual(self.o.get("u-noncanon"), "True"); self.assertEqual(self.o.get("i-noncanon"), "True")
        self.assertEqual(self.o.get("gen-neg"), "True"); self.assertEqual(self.o.get("meth-neg"), "True")
    def test_positive_boundaries_and_generic(self):
        for k in ("u-bound", "i-bound", "i-range", "gen-rt", "meth-rt"): self.assertEqual(self.o.get(k), "True", k)
    def test_positive_pe_alignment(self):
        self.assertEqual(self.o.get("counts"), "(Just 4,Just 3,Just 4,Just 1,Nothing)")
        self.assertEqual(self.o.get("specs"), "1"); self.assertEqual(self.o.get("determ"), "True")
        self.assertEqual(self.o.get("parents"), '["P.A","P.A","P.B","P.C"]')
if __name__ == "__main__": unittest.main()
