#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w287-g10 roundtrip+dead-cast triad. Regression: reader accepted
unbounded array/vector lengths, huge address spaces, packed/vararg>1, wrapping
CC ids; writer emitted TyPtrAddr<=0/over-cap/negative-CCOther; eliminator
missed trunc(zext), fneg(fneg), identity arithmetic, const bitcast(ptrtoint).
Positive: byte-equal round-trip, boundaries, Java magic. Negative: fail closed."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]; LLVM = ROOT / "native-hs" / "llvm"; STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
HARNESS = r'''
module Main (main) where
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import LlvmCastEliminator (eliminateCastSoup, pruneNarrowingCasts)
import qualified Data.ByteString as BS
import Control.Exception (SomeException, try, evaluate)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
i32, i64 :: LlvmType
i32 = TyInt 32; i64 = TyInt 64
launder0 :: LlvmConst
launder0 = ConstPtrToInt i64 (ConstGlobalAddr "g0")
g0 :: LlvmGlobal
g0 = LlvmGlobal "g0" LExternal VDefault False i64 (Just (ConstInt i64 7)) Nothing Nothing UANone []
fn :: String -> LlvmType -> [(LlvmType, [LlvmAttr])] -> [LlvmInst] -> LlvmFunc
fn n rt ps body = LlvmFunc n LExternal VDefault CCC rt ps [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" body])
soup :: LlvmModule; soup = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [g0] []
  [ fn "f" i32 [(TyPtr, []), (i32, [])]
      [ ICast CPtrToInt (ValArg 0) i64, ICast CIntToPtr (ValTmp 0) TyPtr
      , ICast CZExt (ValArg 1) i64, ICast CTrunc (ValTmp 2) i32
      , IBinop BAdd [] i32 (ValTmp 3) (ValConst (ConstInt i32 0))
      , IRet (Just (i32, ValTmp 4)) ]
  , fn "nf" TyDouble [(TyDouble, [])] [IFNeg TyDouble (ValArg 0), IFNeg TyDouble (ValTmp 0), IRet (Just (TyDouble, ValTmp 1))] ] False
cmod :: LlvmModule; cmod = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [g0] []
  [ fn "cf" TyPtr [] [IRet (Just (TyPtr, ValConst (ConstBitCast TyPtr launder0)))]
  , fn "cg" i64 [] [IRet (Just (i64, ValConst (ConstBitCast i64 launder0)))] ] False
instsOf :: LlvmModule -> String -> [LlvmInst]
instsOf m n = [i | f <- modFuncs m, funName f == n, Just bs <- [funBody f], b <- bs, i <- blockInsts b]
badGlob :: LlvmType -> LlvmModule
badGlob ty = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [LlvmGlobal "g" LExternal VDefault False ty Nothing Nothing Nothing UANone []] [] [] False
tryEnc :: LlvmModule -> IO String
tryEnc m = do r <- try (evaluate (length (BS.unpack (encodeModule m)))) :: IO (Either SomeException Int); return (either (\e -> "EXC " ++ show e) (\n -> "OK " ++ show n) r)
tryF :: BS.ByteString -> IO String
tryF bs = do r <- try (evaluate (length (show (thawBitcode bs)))) :: IO (Either SomeException Int); return (either (\e -> "EXCEPTION " ++ show e) (\_ -> case thawBitcode bs of Left e -> "LEFT " ++ e; Right m -> "RIGHT eqBytes=" ++ show (encodeModule m == bs)) r)
die :: String -> IO (); die m = putStrLn ("FAIL " ++ m) >> exitFailure
leg :: String -> Bool -> IO (); leg n b = if b then putStrLn ("ok " ++ n) else die n
main :: IO ()
main = do
  getArgs >>= \args -> case args of
    (f:_) -> do bs <- BS.readFile f; tryF bs >>= putStrLn . ("file " ++)
    [] -> do
      let bs = encodeModule soup; m1 = eliminateCastSoup soup; m1c = eliminateCastSoup cmod; (m2, n2) = pruneNarrowingCasts soup
          purelegs = [ ("rt-roundtrip", case thawBitcode bs of Right m -> encodeModule m == bs; Left _ -> False)
                     , ("cast-noadd", not (any (\i -> case i of IBinop BAdd _ _ _ _ -> True; _ -> False) (instsOf m1 "f")))
                     , ("cast-ret", last (instsOf m1 "f") == IRet (Just (i32, ValTmp 1)))
                     , ("cast-constptr", instsOf m1c "cf" == [IRet (Just (TyPtr, ValConst (ConstGlobalAddr "g0")))])
                     , ("cast-consti64", instsOf m1c "cg" == [IRet (Just (i64, ValConst launder0))])
                     , ("cast-fneg", instsOf m1 "nf" == [IRet (Just (TyDouble, ValArg 0))])
                     , ("prune-zext", n2 >= 1 && not (any (\i -> case i of ICast CTrunc _ _ -> True; _ -> False) (instsOf m2 "f")) && last (instsOf m2 "f") == IRet (Just (i32, ValTmp 3))) ]
      mapM_ (uncurry leg) purelegs
      let badCC = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [LlvmFunc "h" LExternal VDefault (CCOther (-3)) i64 [] [] [] Nothing Nothing UANone Nothing Nothing] False
          wchecks = [ ("cast-encodes", m1, "OK "), ("cast-encodes-c", m1c, "OK "), ("w-addr-neg", badGlob (TyPtrAddr (-1)), "address space"), ("w-addr-zero", badGlob (TyPtrAddr 0), "W287 writer: address space out of range"), ("w-array-huge", badGlob (TyArray 16777217 (TyInt 8)), "W287 writer: array length exceeds bound"), ("w-vector-huge", badGlob (TyVector 16777217 i32), "W287 writer: vector length exceeds bound"), ("w-cc-neg", badCC, "W287 writer: calling convention out of range"), ("w-array-bound", badGlob (TyArray 16777216 (TyInt 8)), "OK "), ("w-addr-ok", badGlob (TyPtrAddr 1), "OK ") ]
      mapM_ (\(n, m, mk) -> do e <- tryEnc m; leg n (mk `isInfixOf` e)) wchecks
      BS.writeFile "seed.bc" bs
'''
def ghc_bin(): return str(sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))[0]) if Path("/nix/store").glob("*ghc-9.14*/bin/ghc") else shutil.which("ghc")
class BW:
    def __init__(self): self.bits = []
    def put(self, v, w): self.bits.extend((v >> i) & 1 for i in range(w))
    def vbr(self, v, w): p, m = w - 1, (1 << (w - 1)) - 1; g, r = v & m, v >> p; self.put(g | ((1 << p) if r else 0), w); (self.vbr(r, w) if r else None)
    def align(self): self.bits.extend([0] * (-len(self.bits) % 32))
    def tobytes(self): self.bits.extend([0] * (-len(self.bits) % 8)); return bytes(sum(b << j for j, b in enumerate(self.bits[i:i+8])) for i in range(0, len(self.bits), 8))
def blk(bw, bid, width, fill, ow):
    bw.put(1, ow); bw.vbr(bid, 8); bw.vbr(width, 4); bw.align(); pos = len(bw.bits); bw.put(0, 32)
    fill(bw); bw.put(0, width); bw.align(); n = (len(bw.bits) - pos - 32) // 32
    for i in range(32): bw.bits[pos + i] = (n >> i) & 1
def urec(c, code, vals, w=2):
    c.put(3, w); c.vbr(code, 6); c.vbr(len(vals), 6)
    for v in vals: c.vbr(v, 6)
def strtab_fill(data):
    def f(c):
        c.put(2, 3); c.vbr(2, 5); c.put(1, 1); c.vbr(1, 8); c.put(0, 1); c.put(5, 3); c.put(4, 3); c.vbr(len(data), 6); c.align()
        for byte in data: c.put(byte, 8)
        c.align()
    return f
def skel(extra=(), cc=0, func=None, funty=(21, [0, 0, 0])):
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    tys = [(2, []), (7, [64])] + list(extra) + [funty]; fidx = len(tys) - 1
    def types(c):
        urec(c, 1, [len(tys)], 2)
        for code, vals in tys: urec(c, code, vals, 2)
    def mod(c):
        urec(c, 1, [2], 2); blk(c, 17, 2, types, 2)
        urec(c, 8, [0, 1, fidx, cc, 0 if func else 1] + [0] * 16, 2)
        if func: blk(c, 12, 2, func, 2)
    blk(bw, 8, 2, mod, 2); blk(bw, 23, 3, strtab_fill(b"f"), 2)
    return bw.tobytes()
def callfill(ccinfo):
    def f(c):
        urec(c, 1, [1], 2); urec(c, 34, [0, ccinfo, 3, 1], 2); urec(c, 10, [], 2)
    return f
JAVA = 'import java.nio.file.*; public final class BcMagic { public static void main(String[] a) throws Exception { byte[] b = Files.readAllBytes(Path.of(a[0])); if (b.length < 4 || b[0] != 66 || b[1] != 67 || (b[2] & 0xff) != 0xC0 || (b[3] & 0xff) != 0xDE) throw new AssertionError("bad magic"); System.out.println("MAGIC-OK " + b.length); } }'
class W287Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w287g10-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); (cls.work / "Main.hs").write_text(HARNESS, encoding="utf-8")
        r = subprocess.run([ghc_bin(), "-O1", *STRICT, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}", "--make", str(cls.work / "Main.hs"), "-o", str(cls.work / "probe")], capture_output=True, timeout=900, cwd=ROOT)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-2000:]
        cls.exe = str(cls.work / "probe"); r = subprocess.run([cls.exe], capture_output=True, timeout=300, cwd=cls.work)
        cls.out = r.stdout.decode(); assert r.returncode == 0, cls.out[-2000:] + r.stderr.decode(errors="ignore")[-500:]
    def thaw(self, data):
        f = self.work / "case.bc"; f.write_bytes(data)
        r = subprocess.run([self.exe, str(f)], capture_output=True, timeout=120, cwd=self.work)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:200]); return r.stdout.decode()
    def test_regression_surface_present(self):
        for name, marks in [("LlvmBitcodeReader.hs", ("W287", "array length exceeds bound", "address space exceeds bound", "bad packed flag", "calling convention")), ("LlvmBitcodeWriter.hs", ("W287 writer: address space out of range", "W287 writer: array length exceeds bound", "W287 writer: calling convention out of range")), ("LlvmCastEliminator.hs", ("W287", "CZExt", "fneg"))]:
            src = (LLVM / name).read_text(encoding="utf-8"); [self.assertIn(mk, src, name) for mk in marks]
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_roundtrip_and_java_magic(self):
        for leg in ("rt-roundtrip", "prune-zext", "w-array-bound", "w-addr-ok"): self.assertIn(f"ok {leg}", self.out)
        self.assertTrue(self.thaw(skel()).startswith("file RIGHT"))
        self.assertTrue(self.thaw(skel(extra=[(11, [16777216, 0])])).startswith("file RIGHT"))
        self.assertTrue(self.thaw(skel(extra=[(25, [0])], func=callfill(0x8000), funty=(21, [0, 0]))).startswith("file RIGHT"))
        src = self.work / "BcMagic.java"; src.write_text(JAVA, encoding="utf-8")
        clsdir = cached_javac([src])
        r = subprocess.run([shutil.which("java"), "-cp", str(clsdir), "BcMagic", str(self.work / "seed.bc")], capture_output=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:300]); self.assertIn("MAGIC-OK", r.stdout.decode())
    def test_negative_reader_bounds(self):
        cases = [("array-huge", skel(extra=[(11, [16777217, 0])]), "array length exceeds bound"), ("vector-huge", skel(extra=[(12, [16777217, 0])]), "vector length exceeds bound"), ("addr-huge", skel(extra=[(25, [16777217])]), "address space exceeds bound"), ("addr-wrap", skel(extra=[(25, [1 << 63])]), "address space"), ("struct-packed", skel(extra=[(18, [2, 0])]), "bad packed flag"), ("fun-vararg", skel(funty=(21, [2, 0, 0])), "bad vararg flag"), ("cc-huge", skel(cc=1 << 63), "calling convention"), ("call-cc-huge", skel(extra=[(25, [0])], func=callfill(1 << 63), funty=(21, [0, 0])), "bad CALL CCInfo")]
        for label, data, mark in cases:
            o = self.thaw(data); self.assertTrue(o.startswith("file LEFT"), f"{label}: {o[:160]!r}"); self.assertIn(mark, o, label)
            for bad in ("EXCEPTION", "CallStack", "Segmentation"): self.assertNotIn(bad, o, label)
if __name__ == "__main__": unittest.main()
