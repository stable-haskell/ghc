#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w278-s10d: LLVM METADATA_BLOCK/PARAMATTR + string-length triad.
Regression: no named METADATA_BLOCK refusal, unchecked PARAMATTR ids and
wrapping valued-attr words, unbounded strings (writer wrapped chars >255).
Positive (+): rich AUwtable/AAlign round-trip; valid PARAMATTR skeleton.
Negative (-): crafted corruptions and bad writer modules refuse by name."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]; LLVM = ROOT / "native-hs" / "llvm"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
HARNESS = r'''
module Main (main) where
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import qualified Data.ByteString as BS
import Control.Exception (SomeException, try, evaluate)
import Control.Monad (unless)
import System.Environment (getArgs)
import System.Exit (exitFailure)
i64,i8,ptr :: LlvmType
i64=TyInt 64; i8=TyInt 8; ptr=TyPtr
decl,mainF :: LlvmFunc
decl=LlvmFunc "callee" LExternal VDefault CCC i64 [(i64,[AAlign 8]),(ptr,[ANonNull])] [AZeroExt] [ANounwind,AUwtable 2] Nothing Nothing UANone Nothing Nothing
mainF=LlvmFunc "main" LExternal VDefault CCGhc i64 [(i64,[])] [] [ANounwind] (Just ".text") (Just 16) UANone Nothing (Just [LlvmBlock "entry" [IRet (Just (i64,ValConst (ConstInt i64 3)))]])
rich,base :: LlvmModule
rich=LlvmModule "arm64-apple-macosx14.0.0" "e-m:e-i64:64" "src.c" [LlvmGlobal "g" LInternal VDefault True i64 (Just (ConstInt i64 7)) (Just ".data") (Just 8) UANone [],LlvmGlobal "s" LExternal VDefault True (TyArray 3 i8) (Just (ConstArray [ConstInt i8 65,ConstInt i8 66,ConstInt i8 0])) Nothing Nothing UANone []] [] [decl,mainF] False
base=LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [] False
uwF,alF :: LlvmFunc
uwF=LlvmFunc "f" LExternal VDefault CCC i64 [(i64,[])] [] [AUwtable 7] Nothing Nothing UANone Nothing Nothing
alF=LlvmFunc "f" LExternal VDefault CCC i64 [(i64,[AAlign 3])] [] [] Nothing Nothing UANone Nothing Nothing
badW :: [(String,LlvmModule)]
badW=[("src-byte",base{modSourceFile="e\x100.c"}),("name-byte",base{modGlobals=[LlvmGlobal "g\x100" LInternal VDefault True i64 Nothing Nothing Nothing UANone []]}),("src-long",base{modSourceFile=replicate 65537 'a'}),("section-byte",base{modGlobals=[LlvmGlobal "g" LInternal VDefault True i64 Nothing (Just ".x\x100") Nothing UANone []]}),("uwtable7",base{modFuncs=[uwF]}),("align3",base{modFuncs=[alF]})]
force :: BS.ByteString -> Either String LlvmModule -> String
force _orig (Left e) = "LEFT " ++ e
force orig (Right m2) = "RIGHT eqBytes=" ++ show (encodeModule m2 == orig)
tryF :: BS.ByteString -> BS.ByteString -> IO String
tryF orig bs = do r <- try (evaluate (length (force orig (thawBitcode bs)))) :: IO (Either SomeException Int); return (either (\e -> "EXCEPTION " ++ show e) (\_ -> force orig (thawBitcode bs)) r)
checkW :: (String,LlvmModule) -> IO Bool
checkW (nm,m) = do
  r <- try (evaluate (length (BS.unpack (encodeModule m)))) :: IO (Either SomeException Int)
  case r of
    Left e -> do putStrLn ("WLEFT " ++ nm ++ " " ++ show e); return True
    Right _ -> do putStrLn ("WFAIL " ++ nm); return False
die :: String -> IO ()
die m = putStrLn ("FAIL " ++ m) >> exitFailure
main :: IO ()
main = do
  args <- getArgs
  case args of
    (f:_) -> do bs <- BS.readFile f; tryF bs bs >>= putStrLn
    [] -> do
      let bs = encodeModule rich
      s <- tryF bs bs
      md <- case thawBitcode bs of Right m2 -> return (m2 == rich); Left _ -> return False
      putStrLn ("rich " ++ s ++ " model=" ++ show md)
      unless ("RIGHT eqBytes=True" == s && md) (die "roundtrip")
      oks <- mapM checkW badW; unless (and oks) (die "writer-neg"); BS.writeFile "rich.bc" bs
'''
def ghc_bin():
    p = shutil.which("ghc")
    if p: return p
    hits = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc")); assert hits; return str(hits[0])
class BW:
    def __init__(self): self.bits = []
    def put(self, v, w): self.bits.extend((v >> i) & 1 for i in range(w))
    def vbr(self, v, w):
        p, m = w - 1, (1 << (w - 1)) - 1
        while True:
            g, v = v & m, v >> p; self.put(g | ((1 << p) if v else 0), w)
            if not v: break
    def align(self):
        while len(self.bits) % 32: self.bits.append(0)
    def tobytes(self):
        while len(self.bits) % 8: self.bits.append(0)
        return bytes(sum(b << j for j, b in enumerate(self.bits[i:i+8])) for i in range(0, len(self.bits), 8))
def blk(bw, bid, width, fill, ow):
    bw.put(1, ow); bw.vbr(bid, 8); bw.vbr(width, 4); bw.align(); pos = len(bw.bits); bw.put(0, 32)
    fill(bw); bw.put(0, width); bw.align(); n = (len(bw.bits) - pos - 32) // 32
    for i in range(32): bw.bits[pos + i] = (n >> i) & 1
def urec(c, code, vals, w=2):
    c.put(3, w); c.vbr(code, 6); c.vbr(len(vals), 6)
    for v in vals: c.vbr(v, 6)
def sub(c, bid, fill, iw=2): blk(c, bid, iw, fill, 2)
def strtab_fill(data):
    def f(c):
        c.put(2, 3); c.vbr(2, 5); c.put(1, 1); c.vbr(1, 8); c.put(0, 1); c.put(5, 3); c.put(4, 3); c.vbr(len(data), 6); c.align()
        for byte in data: c.put(byte, 8)
        c.align()
    return f
def skeleton(extra, stab=b"", topmeta=False):
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    def mod(c): urec(c, 1, [2], 2); sub(c, 17, lambda x: urec(x, 1, [0], 2)); extra(c)
    blk(bw, 8, 2, mod, 2); blk(bw, 23, 3, strtab_fill(stab), 2)
    if topmeta: blk(bw, 14, 2, lambda c: None, 2)
    return bw.tobytes()
def grp(entries): return lambda c: sub(c, 10, lambda x: [urec(x, 3, e, 2) for e in entries])
def lst(entries): return lambda c: sub(c, 9, lambda x: [urec(x, 2, e, 2) for e in entries])
def both(g, l):
    def e(c): grp([g])(c); lst([l])(c)
    return e
class W278Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w278-s10d-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); (cls.work / "Main.hs").write_text(HARNESS, encoding="utf-8")
        r = subprocess.run([ghc_bin(), "-O1", *STRICT, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}", "--make", str(cls.work / "Main.hs"), "-o", str(cls.work / "probe")], capture_output=True, timeout=900, cwd=ROOT)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-2000:]
        cls.exe = str(cls.work / "probe"); r = subprocess.run([cls.exe], capture_output=True, timeout=300, cwd=cls.work)
        cls.out = r.stdout.decode(); assert r.returncode == 0, cls.out[-2000:] + r.stderr.decode(errors="ignore")[-500:]
        cls.seed = (cls.work / "rich.bc").read_bytes()
    def thaw(self, data):
        f = self.work / "case.bc"; f.write_bytes(data)
        r = subprocess.run([self.exe, str(f)], capture_output=True, timeout=120, cwd=self.work)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:200]); return r.stdout.decode()
    def test_regression_named_bounds_present(self):
        for fn in ("LlvmBitcodeReader.hs", "LlvmBitcodeWriter.hs"):
            text = (LLVM / fn).read_text(encoding="utf-8")
            for n in ("W278", "maxStringBytes", "METADATA_BLOCK"): self.assertIn(n, text, fn)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_roundtrip_and_valid_paramattr(self):
        self.assertIn("rich RIGHT eqBytes=True model=True", self.out)
        self.assertTrue(self.thaw(skeleton(both([1, 0, 0, 18], [1]))).startswith("RIGHT"))
        self.assertIn("RIGHT eqBytes=True", self.thaw(self.seed))
    def test_negative_writer(self):
        for nm, mark in [("src-byte", "string byte out of range"), ("name-byte", "string byte out of range"), ("section-byte", "string byte out of range"), ("src-long", "string length exceeds bound"), ("uwtable7", "bad uwtable value"), ("align3", "invalid attribute alignment")]:
            line = [ln for ln in self.out.splitlines() if ln.startswith(f"WLEFT {nm} ")]
            self.assertTrue(line, nm + ": " + self.out[-500:]); self.assertIn(mark, line[0], nm)
    def test_negative_reader_crafted(self):
        F, U = 4294967295, 0xFFFFFFFFFFFFFFFF
        cases = [("metadata-nested", skeleton(lambda c: sub(c, 14, lambda x: None)), "METADATA_BLOCK"), ("metadata-top", skeleton(lambda c: None, topmeta=True), "METADATA_BLOCK"), ("group-nonseq", skeleton(grp([[7, F, 0, 18]])), "non-sequential"), ("group-empty", skeleton(grp([[1, 0]])), "empty attribute group"), ("group-badindex", skeleton(grp([[1, 20000000, 0, 18]])), "attribute index"), ("group-uwtable", skeleton(grp([[1, F, 1, 33, 99]])), "bad uwtable value"), ("group-align3", skeleton(grp([[1, 0, 1, 1, 3]])), "bad attribute align"), ("group-alignwrap", skeleton(grp([[1, 0, 1, 1, U]])), "bad attribute align"), ("list-empty", skeleton(both([1, 0, 0, 18], [])), "empty attribute list"), ("list-unknown", skeleton(both([1, 0, 0, 18], [9])), "unknown attribute group"), ("list-zero", skeleton(both([1, 0, 0, 18], [0])), "unknown attribute group"), ("list-dup", skeleton(both([1, 0, 0, 18], [1, 1])), "duplicate attribute group in list"), ("triple-long", skeleton(lambda c: urec(c, 2, [97] * 65537, 2)), "string length exceeds bound"), ("name-long", skeleton(lambda c: urec(c, 7, [0, 65537] + [0] * 18, 2), b"a" * 65537), "string length exceeds bound")]
        for label, data, mark in cases:
            o = self.thaw(data); self.assertTrue(o.startswith("LEFT"), f"{label}: {o[:160]!r}"); self.assertIn(mark, o, label)
            for bad in ("EXCEPTION", "CallStack", "Segmentation"): self.assertNotIn(bad, o, label)
if __name__ == "__main__": unittest.main()
