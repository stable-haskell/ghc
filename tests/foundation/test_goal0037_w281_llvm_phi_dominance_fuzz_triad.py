#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w281-s10d: LLVM PHI dominance / dangling-BB / truncated-body triad.
Regression: reader accepted malformed PHIs the writer refuses (empty incoming
lists, ungrouped PHIs, duplicate/non-predecessor incoming blocks, PHI operands
defined in blocks not dominating the incoming predecessor), returning modules
that crash re-encoding instead of failing closed.
Positive (+): writer round-trips for plain ret, loop-header PHI (back-edge
operand's block dominates the latch), and diamond PHI.
Negative (-): crafted PHI/dangling-BB records and truncated function bodies
refuse by name -- never crash, hang, or silently accept."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]; LLVM = ROOT / "native-hs" / "llvm"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
U = 0xFFFFFFFFFFFFFFFF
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
i64 :: LlvmType
i64 = TyInt 64
mkFun :: String -> LlvmType -> [(LlvmType,[LlvmAttr])] -> [LlvmBlock] -> LlvmFunc
mkFun n r ps b = LlvmFunc n LExternal VDefault CCC r ps [] [] Nothing Nothing UANone Nothing (Just b)
mkMod :: LlvmFunc -> LlvmModule
mkMod f = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [f] False
seedF, loopF, diaF, badF :: LlvmFunc
seedF = mkFun "main" i64 [(i64,[])] [LlvmBlock "entry" [IRet (Just (i64,ValConst (ConstInt i64 3)))]]
loopF = mkFun "loop" i64 [(i64,[])] [LlvmBlock "entry" [IBr "bb1"], LlvmBlock "bb1" [IPhi i64 [(ValConst (ConstInt i64 0),"entry"),(ValTmp 1,"bb1")], IBinop BAdd [] i64 (ValTmp 0) (ValConst (ConstInt i64 1)), IBr "bb1"]]
diaF = mkFun "dia" i64 [(TyInt 1,[])] [LlvmBlock "entry" [ICondBr (ValArg 0) "bb1" "bb2"], LlvmBlock "bb1" [IBr "bb3"], LlvmBlock "bb2" [IBr "bb3"], LlvmBlock "bb3" [IPhi i64 [(ValConst (ConstInt i64 1),"bb1"),(ValConst (ConstInt i64 2),"bb2")], IRet (Just (i64,ValTmp 0))]]
badF = mkFun "bad" i64 [(i64,[])] [LlvmBlock "entry" [IPhi i64 [], IRet Nothing]]
force :: BS.ByteString -> Either String LlvmModule -> String
force _orig (Left e) = "LEFT " ++ e
force orig (Right m2) = "RIGHT eqBytes=" ++ show (encodeModule m2 == orig)
tryF :: BS.ByteString -> BS.ByteString -> IO String
tryF orig bs = do r <- try (evaluate (length (force orig (thawBitcode bs)))) :: IO (Either SomeException Int); return (either (\e -> "EXCEPTION " ++ show e) (\_ -> force orig (thawBitcode bs)) r)
die :: String -> IO ()
die m = putStrLn ("FAIL " ++ m) >> exitFailure
probe :: String -> LlvmFunc -> IO ()
probe lbl f = do
  let bs = encodeModule (mkMod f)
  s <- tryF bs bs
  md <- case thawBitcode bs of Right m2 -> return (m2 == mkMod f); Left _ -> return False
  putStrLn (lbl ++ " " ++ s ++ " model=" ++ show md); unless ("RIGHT eqBytes=True" == s && md) (die lbl)
main :: IO ()
main = do
  args <- getArgs
  case args of
    (f:_) -> do bs <- BS.readFile f; tryF bs bs >>= putStrLn . ("file " ++)
    [] -> do probe "seed" seedF; probe "loop" loopF; probe "diamond" diaF
             r <- try (evaluate (BS.length (encodeModule (mkMod badF)))) :: IO (Either SomeException Int)
             putStrLn ("badphi " ++ either (\e -> "EXCEPTION " ++ show e) (\n -> "ENCODED len=" ++ show n) r)
             BS.writeFile "seed.bc" (encodeModule (mkMod seedF))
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
def skeleton(func=None):
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    funrec = [0, 1, 1, 0, 0 if func else 1] + [0] * 16
    def types(c): urec(c, 1, [2], 2); urec(c, 7, [64], 2); urec(c, 21, [0, 0, 0], 2)
    def mod(c):
        urec(c, 1, [2], 2); sub(c, 17, types); urec(c, 8, funrec, 2)
        if func: sub(c, 12, func)
    blk(bw, 8, 2, mod, 2); blk(bw, 23, 3, strtab_fill(b"f"), 2); return bw.tobytes()
def F(recs):
    def f(c):
        for code, vals in recs: urec(c, code, vals, 2)
    return f
B1 = (2, [U, 0, 1, 0]); B2 = (2, [2, 2, 0]); RETV = (10, [])
class W281Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w281-s10d-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); (cls.work / "Main.hs").write_text(HARNESS, encoding="utf-8")
        r = subprocess.run([ghc_bin(), "-O1", *STRICT, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}", "--make", str(cls.work / "Main.hs"), "-o", str(cls.work / "probe")], capture_output=True, timeout=900, cwd=ROOT)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-2000:]
        cls.exe = str(cls.work / "probe"); r = subprocess.run([cls.exe], capture_output=True, timeout=300, cwd=cls.work)
        cls.out = r.stdout.decode(); assert r.returncode == 0, cls.out[-2000:] + r.stderr.decode(errors="ignore")[-500:]
    def thaw(self, data):
        f = self.work / "case.bc"; f.write_bytes(data)
        r = subprocess.run([self.exe, str(f)], capture_output=True, timeout=120, cwd=self.work)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:200]); return r.stdout.decode()
    def assertLeft(self, label, data, mark):
        o = self.thaw(data); self.assertTrue(o.startswith("file LEFT"), f"{label}: {o[:160]!r}"); self.assertIn(mark, o, label)
        for bad in ("EXCEPTION", "CallStack", "Segmentation"): self.assertNotIn(bad, o, label)
    def test_regression_surface_present(self):
        src = (LLVM / "LlvmBitcodeReader.hs").read_text(encoding="utf-8")
        for n in ("W281", "PHI with no incoming", "PHI entries do not match predecessors", "PHI operand does not dominate", "phi not grouped"): self.assertIn(n, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_roundtrips(self):
        for lbl in ("seed", "loop", "diamond"): self.assertIn(f"{lbl} RIGHT eqBytes=True model=True", self.out)
        self.assertIn("badphi EXCEPTION", self.out); self.assertIn("phi with no incoming", self.out)
        self.assertTrue(self.thaw(skeleton()).startswith("file RIGHT"))
        self.assertTrue(self.thaw(skeleton(func=F([(1, [1]), B1, B2, (10, [2])]))).startswith("file RIGHT"))
    def test_negative_malformed_phi(self):
        cases = [("phi-empty", skeleton(func=F([(1, [1]), (16, [0]), RETV])), "PHI with no incoming"), ("phi-ungrouped", skeleton(func=F([(1, [1]), B1, (16, [0, 2, 0]), RETV])), "phi not grouped"), ("phi-wrong-pred", skeleton(func=F([(1, [2]), (11, [1]), (16, [0, 2, 1]), RETV])), "PHI entries do not match predecessors"), ("phi-dup-pred", skeleton(func=F([(1, [2]), (11, [1]), (16, [0, 2, 0, 2, 0]), RETV])), "PHI entries do not match predecessors"), ("phi-missing-pred", skeleton(func=F([(1, [3]), (11, [1]), (16, [0, 2, 0]), (11, [2]), (11, [1])])), "PHI entries do not match predecessors"), ("phi-dominance", skeleton(func=F([(1, [3]), (11, [1]), (16, [0, 3, 0, 2, 2]), (11, [2]), B1, B2, (11, [1])])), "PHI operand does not dominate")]
        for label, data, mark in cases: self.assertLeft(label, data, mark)
    def test_negative_dangling_bb_and_truncated_body(self):
        cases = [("br-dangling", skeleton(func=F([(1, [1]), (11, [5])])), "unknown block"), ("phi-bb-dangling", skeleton(func=F([(1, [1]), (16, [0, 2, 9]), RETV])), "unknown block"), ("no-terminator", skeleton(func=F([(1, [1]), B1])), "terminator"), ("empty-body", skeleton(func=F([(1, [1])])), "without instructions"), ("decl-mismatch", skeleton(func=F([(1, [2]), RETV])), "DECLAREBLOCKS count mismatch"), ("phi-odd-operands", skeleton(func=F([(1, [1]), (16, [0, 2]), RETV])), "bad PHI record")]
        for label, data, mark in cases: self.assertLeft(label, data, mark)
        good = skeleton(func=F([(1, [1]), B1, B2, (10, [2])]))
        for label, data in [("trunc-tail", good[:-3]), ("trunc-mid", good[:len(good) // 2]), ("trunc-head", good[:20])]:
            o = self.thaw(data); self.assertTrue(o.startswith("file LEFT"), f"{label}: {o[:120]!r}")
            for bad in ("EXCEPTION", "CallStack", "Segmentation"): self.assertNotIn(bad, o, label)
if __name__ == "__main__": unittest.main()
