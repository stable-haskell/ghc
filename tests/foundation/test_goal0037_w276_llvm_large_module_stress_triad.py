# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s10d triad: LLVM >300-function stress & reader fuzz.

Regression: a 320-function module must thaw and re-encode byte-identically
(reader drift at scale would break encodeModule . thawBitcode . encodeModule),
and truncating that large module at its tail boundary must refuse, not
succeed partially whenever the cut lands short of the final STRTAB block.
Positive (+): 320 distinct defined functions serialize deterministically
(two encodes byte-identical), thaw to 320 in order, re-encode byte-identical,
and verify/disassemble under external llvm-dis/opt when available.
Negative (-): empty/bad-magic/zero input, truncations (4, half, -1, -16),
trailing garbage, and mid-stream bit flips are all Left; sampled truncation
and single-byte-flip fuzz over the whole 320-function encoding yields zero
exceptions (no crash/hang) under a bounded timeout.

No .cabal exists for this lane: the canonical Makefile ghc --make build is
mirrored here with the strict warning set (generated harness in tmp only).
Regression (w276): a global-address function prefix crashed the writer
("prefix constant not numbered") and duplicate symbol names were accepted
by the reader; both now round-trip or refuse cleanly (PREFIX-OK below).
"""
from __future__ import annotations
import glob, re, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
HARNESS = r'''module Main (main) where
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits (xor)
import Control.Exception (SomeException, try, evaluate)
import Control.Monad (unless)
import System.Environment (getArgs)
import System.Exit (exitFailure)
i64 :: LlvmType
i64 = TyInt 64
mkFun :: Int -> LlvmFunc
mkFun n = LlvmFunc { funName = "f" ++ show n, funLinkage = LExternal,
  funVisibility = VDefault, funCallConv = CCC, funRetType = i64,
  funParams = [(i64, [])], funRetAttrs = [], funAttrs = [ANounwind],
  funSection = Nothing, funAlign = Nothing, funUnnamedAddr = UANone,
  funPrefixData = Nothing, funBody = Just [LlvmBlock "entry"
    [IBinop BAdd [] i64 (ValArg 0) (ValConst (ConstInt i64 (toInteger n))),
     IRet (Just (i64, ValTmp 0))]] }
bigMod :: LlvmModule
bigMod = LlvmModule { modTriple = "arm64-apple-macosx14.0.0", modDataLayout = "",
  modSourceFile = "stress", modGlobals = [], modAliases = [],
  modFuncs = map mkFun [0..319], modThinLtoSummary = False }
flipBs :: Int -> Int -> ByteString -> ByteString
flipBs i m bs = BS.pack (zipWith (\j b -> if j == i then b `xor` fromIntegral m else b) [0..] (BS.unpack bs))
force :: ByteString -> Either String LlvmModule -> String
force _orig (Left e) = "LEFT " ++ e
force orig (Right m) = "RIGHT " ++ show (length (modFuncs m)) ++ " " ++ show (encodeModule m == orig)
tryForce :: ByteString -> ByteString -> IO String
tryForce orig bs = do
  r <- try (evaluate (length (force orig (thawBitcode bs)))) :: IO (Either SomeException Int)
  return (either (\e -> "EXCEPTION " ++ show e) (\_ -> force orig (thawBitcode bs)) r)
die :: String -> IO a
die m = putStrLn ("FAIL " ++ m) >> exitFailure
main :: IO ()
main = do
  (out : _) <- getArgs
  let bs1 = encodeModule bigMod
  unless (bs1 == encodeModule bigMod) (die "determinism")
  BS.writeFile out bs1
  pos <- tryForce bs1 bs1
  unless ("RIGHT 320 True" `elem` [pos]) (die ("positive " ++ pos))
  putStrLn ("POSITIVE funcs=320 det=True roundtrip=True bytes=" ++ show (BS.length bs1))
  let pfx = bigMod { modFuncs = zipWith (\i f -> if i == (0 :: Int) then f { funPrefixData = Just (TyPtr, ConstGlobalAddr "f120") } else f) ([0..] :: [Int]) (modFuncs bigMod) }
  pfxRes <- tryForce (encodeModule pfx) (encodeModule pfx)
  unless (pfxRes == "RIGHT 320 True") (die ("prefix " ++ pfxRes))
  putStrLn "PREFIX-OK"
  let bad = [("empty", BS.empty), ("magicflip", flipBs 0 255 bs1),
        ("zeros", BS.pack (replicate 100 0)), ("trunc4", BS.take 4 bs1),
        ("trunc-half", BS.take (BS.length bs1 `div` 2) bs1),
        ("trunc-1", BS.take (BS.length bs1 - 1) bs1),
        ("trunc-16", BS.take (BS.length bs1 - 16) bs1),
        ("append", bs1 <> BS.pack [0]), ("midflip", flipBs (BS.length bs1 `div` 2) 255 bs1),
        ("flip20", flipBs 20 255 bs1), ("flip100", flipBs 100 255 bs1), ("dup5403", flipBs 5403 90 bs1)]
  badRes <- mapM (\(nm, bs) -> tryForce bs1 bs >>= \s -> putStrLn ("NEGATIVE " ++ nm ++ ": " ++ s) >> return s) bad
  unless (all (\s -> take 4 s == "LEFT") badRes) (die "negative-not-all-left")
  putStrLn ("NEGATIVE-OK " ++ show (length badRes))
  let fuzz = [BS.take i bs1 | i <- [0,101..BS.length bs1]]
             ++ [flipBs i 255 bs1 | i <- [0,53..BS.length bs1 - 1]]
             ++ [flipBs i 90 bs1 | i <- [3,111..BS.length bs1 - 1]]
  fuzzRes <- mapM (tryForce bs1) fuzz
  let exc = length [() | s <- fuzzRes, take 9 s == "EXCEPTION"]
  putStrLn ("FUZZ total=" ++ show (length fuzzRes) ++ " exceptions=" ++ show exc)
  unless (exc == 0) (die "fuzz-exception")
'''
def _run(a, t=600):
    return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    c = shutil.which("ghc")
    if c and "9.14" in _run([c, "--version"], 60).stdout.decode():
        return c
    hits = sorted(glob.glob("/nix/store/*ghc*9.14*/bin/ghc"))
    if hits:
        return hits[0]
    raise unittest.SkipTest("no pinned GHC 9.14")
def _llvm(name: str):
    hits = sorted(glob.glob(f"/nix/store/*-llvm-21*/bin/{name}"))
    return hits[0] if hits else shutil.which(name)
class W276LlvmLargeModuleStressTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = _ghc()
        cls.tmp = tempfile.TemporaryDirectory(prefix="w276-s10d-")
        w = Path(cls.tmp.name)
        (w / "Main.hs").write_text(HARNESS)
        cls.bc, exe = w / "big.bc", w / "harness"
        p = _run([cls.ghc, "-O2", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
                  "-Wincomplete-record-updates", "-inative-hs/llvm", "--make", str(w / "Main.hs"),
                  "-outputdir", str(w / "obj"), "-o", str(exe)], 900)
        assert p.returncode == 0, p.stdout.decode()[-3000:]
        p = _run([str(exe), str(cls.bc)], 300)
        cls.out = p.stdout.decode()
        assert p.returncode == 0, cls.out[-3000:]
    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()
    def test_regression_320_roundtrip_and_tail_truncation(self):
        self.assertIn("POSITIVE funcs=320 det=True roundtrip=True", self.out); self.assertIn("PREFIX-OK", self.out); self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        self.assertIn("NEGATIVE trunc-1: LEFT", self.out); self.assertIn("NEGATIVE trunc-16: LEFT", self.out); self.assertIn("NEGATIVE trunc-half: LEFT", self.out)
    def test_positive_deterministic_and_external_verify(self):
        m = re.search(r"POSITIVE .*bytes=(\d+)", self.out); self.assertIsNotNone(m); self.assertGreater(int(m.group(1)), 10000)
        dis, opt = _llvm("llvm-dis"), _llvm("opt")
        if not dis or not opt:
            raise unittest.SkipTest("no pinned llvm-dis/opt")
        p = _run([dis, str(self.bc), "-o", "-"], 180)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        self.assertGreaterEqual(p.stdout.decode().count("define "), 320)
        self.assertIn("@f319", p.stdout.decode())
        p = _run([opt, "-passes=verify", "-disable-output", str(self.bc)], 180)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
    def test_negative_corrupt_refused_and_fuzz_no_crash(self):
        self.assertIn("NEGATIVE-OK 12", self.out); self.assertIn('NEGATIVE dup5403: LEFT bitcode: duplicate symbol name: "f30"', self.out)
        self.assertNotIn("EXCEPTION", self.out); self.assertNotIn("FAIL ", self.out)
        m = re.search(r"FUZZ total=(\d+) exceptions=0", self.out); self.assertIsNotNone(m, self.out[-1000:]); self.assertGreaterEqual(int(m.group(1)), 500)
if __name__ == "__main__":
    unittest.main()
