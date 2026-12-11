#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w290-g05 bitcode-bound + dead-cast triad. Regression: CCOther ids past 8191 encoded/thawed unchecked; same-width trunc/zext/sext + trunc(trunc) dead casts survived. Positive: 8191 boundary, identity folds, round-trip, Java magic. Negative: fail closed."""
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
import Data.Word (Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
i16, i32, i64 :: LlvmType
i16 = TyInt 16; i32 = TyInt 32; i64 = TyInt 64
g1 :: LlvmGlobal
g1 = LlvmGlobal "g1" LExternal VDefault False i64 (Just (ConstTrunc i64 (ConstInt i64 7))) Nothing Nothing UANone []
fn :: String -> LlvmType -> [(LlvmType, [LlvmAttr])] -> [LlvmInst] -> LlvmFunc
fn n rt ps body = LlvmFunc n LExternal VDefault CCC rt ps [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" body])
soup :: LlvmModule; soup = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [g1] []
  [ fn "f" i64 [(i32, []), (i64, [])]
      [ ICast CTrunc (ValArg 0) i32, ICast CZExt (ValTmp 0) i32
      , ICast CSExt (ValArg 1) i64, ICast CZExt (ValTmp 1) i64
      , IBinop BXor [] i64 (ValTmp 3) (ValTmp 2)
      , IRet (Just (i64, ValTmp 4)) ]
  , fn "fp" TyDouble [(TyDouble, [])]
      [ICast CFPTrunc (ValArg 0) TyDouble, IRet (Just (TyDouble, ValTmp 0))] ] False
pmod :: LlvmModule; pmod = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] []
  [ fn "pf" i16 [(i64, [])]
      [ICast CTrunc (ValArg 0) i32, ICast CTrunc (ValTmp 0) i16, IRet (Just (i16, ValTmp 1))]
  , fn "pn" i32 [(i64, [])]
      [ICast CTrunc (ValArg 0) i16, ICast CTrunc (ValTmp 0) i32, IRet (Just (i32, ValTmp 1))] ] False
ccMod :: Int -> LlvmModule
ccMod n = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [LlvmFunc "h" LExternal VDefault (CCOther n) i64 [] [] [] Nothing Nothing UANone Nothing Nothing] False
instsOf :: LlvmModule -> String -> [LlvmInst]
instsOf m n = [i | f <- modFuncs m, funName f == n, Just bs <- [funBody f], b <- bs, i <- blockInsts b]
globInitOf :: LlvmModule -> String -> Maybe LlvmConst
globInitOf m n = case [gi | g <- modGlobals m, globName g == n, Just gi <- [globInit g]] of { (gi : _) -> Just gi; [] -> Nothing }
pnOrig :: [LlvmInst]; pnOrig = [ICast CTrunc (ValArg 0) i16, ICast CTrunc (ValTmp 0) i32, IRet (Just (i32, ValTmp 1))]
tryEnc :: LlvmModule -> IO String
tryEnc m = do r <- try (evaluate (length (BS.unpack (encodeModule m)))) :: IO (Either SomeException Int); return (either (\e -> "EXC " ++ show e) (\n -> "OK " ++ show n) r)
tryF :: BS.ByteString -> IO String
tryF bs = do r <- try (evaluate (length (show (thawBitcode bs)))) :: IO (Either SomeException Int); return (either (\e -> "EXCEPTION " ++ show e) (\_ -> case thawBitcode bs of Left e -> "LEFT " ++ e; Right m -> "RIGHT eqBytes=" ++ show (encodeModule m == bs)) r)
safeEnc :: LlvmModule -> IO (Maybe BS.ByteString)
safeEnc m = do r <- try (evaluate (BS.unpack (encodeModule m))) :: IO (Either SomeException [Word8]); return (either (const Nothing) (Just . BS.pack) r)
die :: String -> IO (); die m = putStrLn ("FAIL " ++ m) >> exitFailure
leg :: String -> Bool -> IO (); leg n b = if b then putStrLn ("ok " ++ n) else die n
main :: IO ()
main = do
  getArgs >>= \args -> case args of
    (f:_) -> do bs <- BS.readFile f; tryF bs >>= putStrLn . ("file " ++)
    [] -> do
      let m1 = eliminateCastSoup soup; (m2, n2) = pruneNarrowingCasts pmod
          purelegs = [ ("id-f", instsOf m1 "f" == [ICast CZExt (ValArg 0) i64, IBinop BXor [] i64 (ValTmp 0) (ValArg 1), IRet (Just (i64, ValTmp 1))])
                     , ("id-fp", instsOf m1 "fp" == [IRet (Just (TyDouble, ValArg 0))])
                     , ("const-trunc", globInitOf m1 "g1" == Just (ConstInt i64 7))
                     , ("prune-tt", n2 >= 1 && instsOf m2 "pf" == [ICast CTrunc (ValArg 0) i32, ICast CTrunc (ValArg 0) i16, IRet (Just (i16, ValTmp 1))])
                     , ("prune-tt-neg", instsOf m2 "pn" == pnOrig) ]
      mapM_ (uncurry leg) purelegs
      mbs <- safeEnc m1
      leg "rt-roundtrip" (case mbs of { Just bs -> case thawBitcode bs of { Right m -> encodeModule m == bs; Left _ -> False }; Nothing -> False })
      mapM_ (\(n, m, mk) -> do e <- tryEnc m; leg n (mk `isInfixOf` e))
        [ ("w-cc-bound", ccMod 8191, "OK "), ("w-cc-over", ccMod 8192, "W290 writer: calling convention out of range")
        , ("w-cc-neg", ccMod (-1), "W287 writer: calling convention out of range"), ("w-cc-huge", ccMod (1099511627776 :: Int), "W290 writer: calling convention out of range") ]
      case mbs of { Just bs -> BS.writeFile "seed.bc" bs; Nothing -> BS.writeFile "seed.bc" (encodeModule (ccMod 8191)) }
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
def strtab_f(c):
    c.put(2, 3); c.vbr(2, 5); c.put(1, 1); c.vbr(1, 8); c.put(0, 1); c.put(5, 3); c.put(4, 3); c.vbr(1, 6); c.align(); c.put(102, 8); c.align()
def skel(cc=0, func=None, funty=(21, [0, 0, 0])):
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    tys = [(2, []), (7, [64]), funty]
    def types(c):
        urec(c, 1, [len(tys)], 2)
        for code, vals in tys: urec(c, code, vals, 2)
    def mod(c):
        urec(c, 1, [2], 2); blk(c, 17, 2, types, 2)
        urec(c, 8, [0, 1, len(tys) - 1, cc, 0 if func else 1] + [0] * 16, 2)
        if func: blk(c, 12, 2, func, 2)
    blk(bw, 8, 2, mod, 2); blk(bw, 23, 3, strtab_f, 2)
    return bw.tobytes()
def callfill(ccw):
    return lambda c: (urec(c, 1, [1], 2), urec(c, 34, [0, ccw, 2, 1], 2), urec(c, 10, [], 2))
JAVA = 'import java.nio.file.*; public final class BcMagic { public static void main(String[] a) throws Exception { byte[] b = Files.readAllBytes(Path.of(a[0])); if (b.length < 4 || b[0] != 66 || b[1] != 67 || (b[2] & 0xff) != 0xC0 || (b[3] & 0xff) != 0xDE) throw new AssertionError("bad magic"); System.out.println("MAGIC-OK " + b.length); } }'
class W290Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w290g05-"); cls.addClassCleanup(cls.td.cleanup)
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
        for name, marks in [("LlvmBitcodeReader.hs", ("W290", "calling convention exceeds bound")), ("LlvmBitcodeWriter.hs", ("W290 writer: calling convention out of range",)), ("LlvmCastEliminator.hs", ("W290",))]:
            src = (LLVM / name).read_text(encoding="utf-8"); [self.assertIn(mk, src, name) for mk in marks]
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_roundtrip_and_java_magic(self):
        for leg in ("rt-roundtrip", "prune-tt", "w-cc-bound"): self.assertIn(f"ok {leg}", self.out)
        self.assertTrue(self.thaw(skel()).startswith("file RIGHT"))
        self.assertTrue(self.thaw(skel(cc=8191)).startswith("file RIGHT"))
        self.assertTrue(self.thaw(skel(func=callfill((8191 << 1) | 0x8000), funty=(21, [0, 0]))).startswith("file RIGHT"))
        src = self.work / "BcMagic.java"; src.write_text(JAVA, encoding="utf-8")
        clsdir = cached_javac([src])
        r = subprocess.run([shutil.which("java"), "-cp", str(clsdir), "BcMagic", str(self.work / "seed.bc")], capture_output=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:300]); self.assertIn("MAGIC-OK", r.stdout.decode())
    def test_negative_bounds_and_dead_casts(self):
        for leg in ("id-f", "id-fp", "const-trunc", "prune-tt-neg", "w-cc-neg", "w-cc-over", "w-cc-huge"): self.assertIn(f"ok {leg}", self.out)
        cases = [("cc-over", skel(cc=8192)), ("cc-huge", skel(cc=1 << 40)), ("call-cc-over", skel(func=callfill((8192 << 1) | 0x8000), funty=(21, [0, 0])))]
        for label, data in cases:
            o = self.thaw(data); self.assertTrue(o.startswith("file LEFT"), f"{label}: {o[:160]!r}"); self.assertIn("calling convention", o, label)
            for bad in ("EXCEPTION", "CallStack", "Segmentation"): self.assertNotIn(bad, o, label)
if __name__ == "__main__": unittest.main()
