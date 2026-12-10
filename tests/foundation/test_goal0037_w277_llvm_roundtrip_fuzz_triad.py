#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277-s10d: LLVM bitcode writer<->reader round-trip + fuzz triad.
Regression: parseBlock recursed on nested ENTER_SUBBLOCK unbounded (2M-deep
chain parsed); now refused at maxBlockDepth (Note [W277 block depth bound]).
Positive (+): rich/empty/thinLTO modules re-encode byte-identically after
thaw (byte parity is the canonical bar; writer canonicalizes global order).
Negative (-): every truncation of the rich seed is Left; every byte flip is
Left, Right, or a named LlvmBitcodeWriter refusal; truncated abbrev blocks,
overlapping (cyclic-length) blocks, and >bound nesting refuse cleanly."""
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
import Data.Bits (xor)
import Control.Exception (SomeException, try, evaluate)
import Control.Monad (unless)
import System.Environment (getArgs)
import System.Exit (exitFailure)
i64,i32,i8,ptr,f64 :: LlvmType
i64=TyInt 64; i32=TyInt 32; i8=TyInt 8; ptr=TyPtr; f64=TyDouble
decl,mainF,voidF :: LlvmFunc
decl=LlvmFunc "callee" LExternal VDefault CCC i64 [(i64,[ANounwind]),(i64,[])] [AZeroExt] [ANounwind] Nothing Nothing UANone Nothing Nothing
mainF=LlvmFunc "main" LExternal VDefault CCGhc i64 [(i64,[]),(i32,[])] [] [ANounwind,ANoInline] (Just ".text") (Just 16) UANone Nothing (Just
  [LlvmBlock "entry" [IAlloca i64 (ValConst (ConstInt i64 1)) (Just 8),IStore (ValArg 0) (ValTmp 0) (Just 8) False,ILoad i64 (ValTmp 0) (Just 8) False,IBinop BAdd [NoSignedWrap] i64 (ValTmp 1) (ValConst (ConstInt i64 5)),ICmp ICmpSgt i64 (ValTmp 2) (ValConst (ConstInt i64 10)),ICondBr (ValTmp 3) "then" "merge"]
  ,LlvmBlock "then" [ICall TailNone CCC (TyFun i64 [i64,i64] False) (ValGlobal "callee") [ValTmp 2,ValConst (ConstInt i64 9)] [],ISwitch i64 (ValTmp 4) "dead" [(ConstInt i64 0,"merge")]]
  ,LlvmBlock "merge" [IPhi i64 [(ValTmp 2,"entry"),(ValTmp 4,"then")],IRet (Just (i64,ValTmp 5))]
  ,LlvmBlock "dead" [IUnreachable]])
voidF=LlvmFunc "sink" LPrivate VHidden CCFast TyVoid [(ptr,[ANonNull])] [] [ANoreturn] Nothing Nothing UAGlobal Nothing (Just [LlvmBlock "entry" [IGetElementPtr False (TyArray 4 i8) (ValArg 0) [ValConst (ConstInt i64 0),ValConst (ConstInt i64 1)],IUnreachable]])
rich :: LlvmModule
rich=LlvmModule "arm64-apple-macosx14.0.0" "e-m:e-i64:64" "src.c"
  [LlvmGlobal "g" LInternal VDefault True i64 (Just (ConstInt i64 7)) (Just ".data") (Just 8) UANone [],LlvmGlobal "s" LExternal VDefault True (TyArray 3 i8) (Just (ConstArray [ConstInt i8 65,ConstInt i8 66,ConstInt i8 0])) Nothing Nothing UANone [AReadOnly],LlvmGlobal "p" LExternal VDefault True ptr (Just (ConstGlobalAddr "g")) Nothing Nothing UANone [],LlvmGlobal "v" LExternal VDefault True (TyVector 2 f64) (Just (ConstVector [ConstDouble 1.5,ConstDouble (-2.5)])) Nothing Nothing UANone [],LlvmGlobal "z" LExternal VDefault False i32 Nothing Nothing Nothing UANone []]
  [LlvmAlias "ga" LExternal VDefault i64 "g" UANone] [decl,mainF,voidF] False
mods :: [(String,LlvmModule)]
mods=[("rich",rich),("empty",LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [] False),("thin",LlvmModule "aarch64-unknown-linux-gnu" "" "t.c" [] [] [decl] True)]
force :: BS.ByteString -> Either String LlvmModule -> String
force _orig (Left e) = "LEFT " ++ e
force orig (Right m2) = "RIGHT eqBytes=" ++ show (encodeModule m2 == orig)
tryF :: BS.ByteString -> BS.ByteString -> IO String
tryF orig bs = do r <- try (evaluate (length (force orig (thawBitcode bs)))) :: IO (Either SomeException Int); return (either (\e -> "EXCEPTION " ++ show e) (\_ -> force orig (thawBitcode bs)) r)
checkM :: (String,LlvmModule) -> IO Bool
checkM (nm,m) = do
  let bs = encodeModule m
  s <- tryF bs bs
  md <- case thawBitcode bs of Right m2 -> return (m2 == m); Left _ -> return False
  putStrLn (nm ++ " " ++ s ++ " model=" ++ show md); return ("RIGHT eqBytes=True" == s)
die :: String -> IO ()
die m = putStrLn ("FAIL " ++ m) >> exitFailure
flipBs :: Int -> BS.ByteString -> BS.ByteString
flipBs i bs = BS.pack [if j == i then b `xor` 255 else b | (j,b) <- zip [0..] (BS.unpack bs)]
main :: IO ()
main = do
  args <- getArgs
  case args of
    (f:_) -> do bs <- BS.readFile f; tryF bs bs >>= putStrLn
    [] -> runAll
runAll :: IO ()
runAll = do
  oks <- mapM checkM mods; unless (and oks) (die "corpus"); BS.writeFile "rich.bc" (encodeModule rich)
  tr <- mapM (tryF (encodeModule rich)) [BS.take n (encodeModule rich) | n <- [0..BS.length (encodeModule rich) - 1]]; unless (all (\s -> take 4 s == "LEFT") tr) (die "trunc"); putStrLn ("TRUNC-OK " ++ show (length tr))
  fz <- mapM (tryF (encodeModule rich)) [flipBs i (encodeModule rich) | i <- [0..BS.length (encodeModule rich) - 1]]; unless (all (\s -> take 9 s /= "EXCEPTION" || take 29 s == "EXCEPTION LlvmBitcodeWriter:") fz) (die "fuzz"); putStrLn ("FUZZ-OK " ++ show (length fz) ++ " bounded=1")
'''
def ghc_bin():
    p = shutil.which("ghc")
    if p: return p
    hits = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc")); assert hits; return str(hits[0])
class BW:
    def __init__(self): self.bits = []
    def put(self, v, w):
        for i in range(w): self.bits.append((v >> i) & 1)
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
def block(bid, width, fill):
    c = BW(); fill(c); c.put(0, width); c.align()
    h = BW(); h.put(1, 2); h.vbr(bid, 8); h.vbr(width, 4); h.align(); h.put(len(c.bits) // 32, 32)
    return h.bits + c.bits
def lit(c, v): c.put(1, 1); c.vbr(v, 8)
def crafted(fill, width=3):
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    bw.bits += block(8, width, fill); return bw.tobytes()
def nested(depth, complete=True):
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    h = BW(); h.put(1, 2); h.vbr(8, 8); h.vbr(3, 4); h.align(); h.put(1 + 3 * depth if complete else 400, 32); bw.bits += h.bits
    ks = range(depth - 1, -1, -1) if complete else range(depth - 1, depth - 201, -1)
    for p, i in enumerate(ks):
        lw = 1 + 3 * i if complete else 2 * (199 - p)
        e = BW(); e.put(1, 3); e.vbr(8, 8); e.vbr(3, 4); e.align(); e.put(lw, 32); bw.bits += e.bits
    if complete:
        bw.put(0, 3); bw.align()
        for _ in range(depth): bw.put(0, 3); bw.align()
    return bw.tobytes()
class W277Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w277-s10d-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); (cls.work / "Main.hs").write_text(HARNESS, encoding="utf-8")
        r = subprocess.run([ghc_bin(), "-O1", *STRICT, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}", "--make", str(cls.work / "Main.hs"), "-o", str(cls.work / "probe")], capture_output=True, timeout=900, cwd=ROOT)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-2000:]
        cls.exe = str(cls.work / "probe")
        r = subprocess.run([cls.exe], capture_output=True, timeout=300, cwd=cls.work)
        cls.out = r.stdout.decode(); assert r.returncode == 0, cls.out[-2000:] + r.stderr.decode(errors="ignore")[-500:]
        cls.seed = (cls.work / "rich.bc").read_bytes()
    def thaw(self, data):
        f = self.work / "case.bc"; f.write_bytes(data)
        r = subprocess.run([self.exe, str(f)], capture_output=True, timeout=60, cwd=self.work)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:200])
        return r.stdout.decode()
    def test_regression_nesting_bound(self):
        text = (LLVM / "LlvmBitcodeReader.hs").read_text(encoding="utf-8")
        for n in ("maxBlockDepth", "Note [W277 block depth bound]", "block nesting depth", "Note [W277 string byte bound]"): self.assertIn(n, text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertIn("LEFT bitcode: block nesting depth", self.thaw(nested(1000)))
        self.assertIn("LEFT bitcode: block nesting depth", self.thaw(nested(1000, complete=False)))
        self.assertIn("LEFT bitcode: missing STRTAB_BLOCK", self.thaw(nested(100)))
    def test_positive_byte_parity(self):
        for nm in ("rich", "empty", "thin"): self.assertIn(f"{nm} RIGHT eqBytes=True", self.out)
        self.assertIn("RIGHT eqBytes=True", self.thaw(self.seed))
    def test_negative_truncated_and_cyclic_abbrev_blocks(self):
        self.assertTrue(self.seed.startswith(b"BC\xc0\xde")); self.assertGreater(len(self.seed), 200)
        self.assertIn(f"TRUNC-OK {len(self.seed)}", self.out); self.assertIn("FUZZ-OK", self.out); self.assertNotIn("EXCEPTION", self.out)
        def abbrev_overrun(c): c.put(2, 3); c.vbr(6, 5); lit(c, 7); c.put(0, 1); c.put(1, 3); c.vbr(8, 5)
        def overlap(c):
            c.put(1, 3); c.vbr(8, 8); c.vbr(3, 4); c.align(); c.put(500, 32); c.put(0, 3); c.align()
        for label, data in [("abbrev-overrun", crafted(abbrev_overrun)), ("abbrev-trunc-eof", crafted(abbrev_overrun)[:-3]), ("overlap-len", crafted(overlap) + b"\x00" * 3000), ("trunc-magic", self.seed[:3])]:
            o = self.thaw(data); self.assertTrue(o.startswith("LEFT"), f"{label}: {o[:120]!r}")
            for mark in ("EXCEPTION", "CallStack", "Segmentation"): self.assertNotIn(mark, o, label)
if __name__ == "__main__":
    unittest.main()
