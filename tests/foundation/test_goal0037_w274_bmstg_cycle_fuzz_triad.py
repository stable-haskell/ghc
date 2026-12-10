#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s8d: .bmstg reader cyclic/oversized-varint + truncation fuzz.

Regression: ``decodeBmstgBytes`` thawed with no stream-size bound, and
the safe guard forced only to WHNF, letting a deferred crash escape.
(+): canonical frame round-trips via pure/checked/stream/input doors.
(-): cyclic runs, oversized/overlong ULEB128, all truncations, trailing
bytes, 1500 seeded mutations refuse: zero crashes/hangs (timeout).
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
UNI = ROOT / "native-hs/mstg/UnifiedMstgPhasePipe.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Control.Exception (SomeException, evaluate, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec (freezeBinary, freezeText)
import UnifiedMstgPhasePipe
gI :: String -> MstgIdent
gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
xI :: MstgIdent
xI = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)
mm :: MstgModule
mm = MstgModule "p" "P" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind (MstgBinder (gI "f") [] Nothing)
    (MClosure "updatable" "dont-care" [] [MstgBinder xI [] Nothing] (MVar xI) Nothing Nothing)]]
good :: BS.ByteString
good = freezeBinary mm
magic :: BS.ByteString
magic = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 3, 0, 0]
nestE :: Int -> MstgExpr
nestE 0 = MVar xI
nestE k = MTick "t" (nestE (k - 1))
deepMm :: MstgModule
deepMm = MstgModule "p" "P" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind (MstgBinder (gI "f") [] Nothing)
    (MClosure "updatable" "dont-care" [] [] (nestE 5000) Nothing Nothing)]]
isLeft :: Either String a -> Bool
isLeft e = either (const True) (const False) e
needle :: String -> BS.ByteString -> Bool
needle n bs = case decodeBmstgBytesChecked bs of Left e -> n `isInfixOf` e; Right _ -> False
lcg :: Int -> Int
lcg s = (s * 1103515245 + 12345) `mod` 2147483648
mutate :: Int -> BS.ByteString -> BS.ByteString
mutate seed bs =
  let s1 = lcg seed
      i = s1 `mod` max 1 (BS.length bs)
      v = fromIntegral ((s1 `div` 65536) `mod` 256) 
      xs = BS.unpack bs
  in BS.pack (take i xs ++ [v] ++ drop (i + 1) xs)
bump :: IORef Int -> IO ()
bump r = modifyIORef' r (+ 1)
fuzzOne :: IORef Int -> IORef Int -> BS.ByteString -> IO ()
fuzzOne crashes accepted bs = do
  d <- try (evaluate (case decodeBmstgBytes bs of
        Left e -> length e
        Right m -> BS.length (freezeBinary m) + BS.length (freezeText m) + length (show m)))
    :: IO (Either SomeException Int)
  case d of
    Left _ -> bump crashes
    Right _ -> do
      s <- try (decodeBmstgBytesCheckedSafe bs) :: IO (Either SomeException (Either String MstgModule))
      case s of
        Left _ -> bump crashes
        Right (Right _) -> bump accepted
        Right (Left _) -> pure ()
main :: IO ()
main = do
  crashes <- newIORef 0
  accepted <- newIORef 0
  safe <- decodeBmstgBytesCheckedSafe good
  stream <- decodeBmstgStreamCheckedSafe good
  putStrLn ("good-checked:" ++ show (either (const False) (\m -> freezeBinary m == good) safe))
  putStrLn ("good-pure:" ++ show (decodeBmstgBytes good == Right mm))
  putStrLn ("good-stream:" ++ show (either (const False) (const True) stream))
  putStrLn ("good-input:" ++ show (decodeInputBytes jvm25Profile LangBmstg good == Right mm))
  putStrLn ("oversize-bound:" ++ show (case decodeBmstgBytes (BS.replicate (maxBmstgInputBytes + 1) 0) of
    Left e -> "exceeds bound" `isInfixOf` e; Right _ -> False))
  putStrLn ("deep-nest:" ++ show (needle "too deep" (freezeBinary deepMm)))
  putStrLn ("cyclic-varint:" ++ show (isLeft (decodeBmstgBytesChecked (magic <> BS.replicate 100000 0x80))))
  putStrLn ("oversized-varint:" ++ show (isLeft (decodeBmstgBytesChecked
    (magic <> BS.pack (replicate 9 0xFF ++ [0x7F])))))
  putStrLn ("overlong-varint:" ++ show (isLeft (decodeBmstgBytesChecked
    (magic <> BS.pack [0x81, 0x00] <> BS.drop 9 good))))
  let truncLefts = length [i | i <- [0 .. BS.length good - 1], isLeft (decodeBmstgBytes (BS.take i good))]
  putStrLn ("trunc-all:" ++ show (truncLefts == BS.length good))
  putStrLn ("trailing:" ++ show (isLeft (decodeBmstgBytesChecked (good <> BS.pack [0]))))
  mapM_ (\k -> fuzzOne crashes accepted (mutate (k * 7919 + 13) good)) [0 .. 1499 :: Int]
  nc <- readIORef crashes
  na <- readIORef accepted
  putStrLn ("fuzz-crashes:" ++ show nc)
  putStrLn ("fuzz-accepted:" ++ show na)
  putStrLn ("fuzz-refused:" ++ show (1500 - na))
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w274-s8d-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/llvm", "native-hs/clr", "native-hs/codegen", "native-hs/wasmgc", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0
        subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}"] + [f"-i{w/'native-hs'/d}" for d in ("jstg", "llvm", "clr", "codegen", "wasmgc", "declscc")]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base",
            "-package", "containers", "-package", "bytestring", "-package", "directory", "-package", "unix", "-package", "filepath",
            *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=180)
        assert p.returncode == 0, p.stderr[-2000:]
    _cache = dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
    return _cache
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        u = UNI.read_text(); head = u.split(") where")[0]
        for n in ("decodeBmstgBytesCheckedSafe", "maxBmstgInputBytes", "bmstgLengthChecked"):
            self.assertIn(n, head)
        self.assertIn("bmstgLengthChecked (BS.length bytes) >> thawBinary", u)
        self.assertIn("BS.length (freezeBinary mm) + BS.length (freezeText mm)", u)
        self.assertIn("Note [Bounded .bmstg front doors]", u)
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive_roundtrip(self):
        for k in ("good-checked", "good-pure", "good-stream", "good-input"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_regression_bound_and_depth(self):
        self.assertEqual(self.o.get("oversize-bound"), "True")
        self.assertEqual(self.o.get("deep-nest"), "True")
    def test_negative_varints_and_truncation(self):
        for k in ("cyclic-varint", "oversized-varint", "overlong-varint", "trunc-all", "trailing"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_fuzz_zero_crash_hang(self):
        self.assertEqual(self.o.get("fuzz-crashes"), "0")
        self.assertGreaterEqual(int(self.o.get("fuzz-refused", "0")), 1300)
if __name__ == "__main__": unittest.main()
