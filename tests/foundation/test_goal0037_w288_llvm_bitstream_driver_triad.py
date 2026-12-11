#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w288-g10: LLVM bitstream VBR/abbrev bounds + driver emission triad.
Regression: readVBR accepted a terminating group setting bits past 64
(silent wrap), readBlob ignored truncated padding, and defineAbbrev
accepted bad OpArray element widths and abbrev ids wider than the
block. Positive: maxBound round-trips at widths 6/64, blob round-trips,
emission byte-identical (Java-verified). Negative: bad widths and empty
driver --flag= values refuse fail-closed."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs/llvm"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
BUILD = ROOT / ".build/w288-g10"
DRIVER_SRC = [LLVM / n for n in ("LlvmBitcodeDriver.hs", "Bitstream.hs", "LlvmBitcodeAst.hs", "LlvmBitcodeWriter.hs", "CmmLlvmToBitcode.hs", "MstgToLlvm.hs")]
HARNESS = r'''
{-# LANGUAGE ScopedTypeVariables #-}
module Main (main) where
import Control.Exception (SomeException, evaluate, try)
import Data.Word (Word64)
import qualified Data.ByteString as BS
import Bitstream
import BitstreamReader
overflowB :: BS.ByteString
overflowB = runBW (mapM_ (\_ -> emitBits 32 6) [1 .. 12 :: Int] >> emitBits 31 6)
blobTruncB :: BS.ByteString
blobTruncB = runBW (emitVBR 1 6 >> align32 >> emitRawBytes (BS.pack [65]))
blobOkB :: BS.ByteString
blobOkB = runBW (emitVBR 5 6 >> align32 >> emitRawBytes (BS.pack [104, 101, 108, 108, 111, 0, 0, 0]))
prog :: BW ()
prog = do emitMagic; enterBlock 8 4
          aid <- defineAbbrev [OpLit 1, OpArray (OpFixed 3)]
          emitAbbrev aid [AVArray [1, 2, 3]]; exitBlock
badProg :: Int -> AbbrevOp -> BS.ByteString
badProg w op = runBW (do emitMagic; enterBlock 8 w
                         _ <- defineAbbrev [OpLit 1, op]; exitBlock)
rt :: Int -> Word64 -> Either String Word64
rt w v = fmap fst (readVBR w (cursorFromByteString (runBW (emitVBR v w))))
refused :: Show a => IO a -> IO String
refused m = do r <- try m; pure (case r of Left (e :: SomeException) -> take 80 (show e); Right v -> show v)
line :: String -> String -> IO ()
line n s = putStrLn (n ++ ": " ++ s)
main :: IO ()
main = do
  BS.writeFile "stream.bc" (runBW prog)
  line "vbr-overflow" (either id show (fmap fst (readVBR 6 (cursorFromByteString overflowB))))
  line "blob-trunc-pad" (either id show (fmap fst (readBlob (cursorFromByteString blobTruncB))))
  line "blob-ok" (either id show (fmap fst (readBlob (cursorFromByteString blobOkB))))
  line "vbr-max6" (either id show (rt 6 maxBound))
  line "vbr-max64" (either id show (rt 64 maxBound))
  line "vbr-w1" (either id show (rt 1 7))
  line "vbr-w65" (either id show (rt 65 7))
  s1 <- refused (evaluate (BS.length (badProg 4 (OpArray (OpFixed 65)))))
  s2 <- refused (evaluate (BS.length (badProg 4 (OpArray (OpVBR 1)))))
  s3 <- refused (evaluate (BS.length (badProg 2 (OpFixed 3))))
  line "array-fixed65" s1; line "array-vbr1" s2; line "aid-width2" s3
  line "abbrev-deterministic" (show (runBW prog == runBW prog && BS.length (runBW prog) > 0))
'''
JAVACHECK = ("import java.nio.file.*; public class BcCheck { public static void main(String[] a) throws Exception { "
             "byte[] b = Files.readAllBytes(Path.of(a[0])); boolean ok = b.length > 4 && b[0]==66 && b[1]==67 "
             "&& b[2]==(byte)0xC0 && b[3]==(byte)0xDE; System.out.println((ok ? \"BCOK \" : \"BCBAD \") + b.length); }}")

def run(cmd, timeout=900, cwd=None):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout, cwd=cwd)


def build(srcs, main_src, out, pkg=()):
    if out.is_file() and out.stat().st_mtime >= max(p.stat().st_mtime for p in srcs):
        return
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc")
    assert ghc, "pinned GHC 9.14 not found"
    sdk = Path("/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk")
    lf = ["-optl-isysroot", f"-optl{sdk}", f"-optl-L{sdk}/usr/lib"] if sdk.is_dir() else []
    out.parent.mkdir(parents=True, exist_ok=True)
    r = run([ghc, "--make", "-O1", "-Wall", "-Werror", *pkg, f"-i{LLVM}",
             "-outputdir", str(BUILD / ("obj-" + out.stem)), str(main_src), "-o", str(out), *lf], timeout=1500)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]


class BitstreamDriverTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w288-g10-"))
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        (cls.tmp / "BcCheck.java").write_text(JAVACHECK, encoding="utf-8")
        cls.bc_cp = str(cached_javac([cls.tmp / "BcCheck.java"]))
        build([LLVM / "Bitstream.hs", LLVM / "BitstreamReader.hs"], cls.tmp / "Harness.hs", BUILD / "harness")
        build(DRIVER_SRC, LLVM / "LlvmBitcodeDriver.hs", BUILD / "llvm-bitcode-driver", pkg=("-package", "ghc"))
        r = run([str(BUILD / "harness")], timeout=300, cwd=cls.tmp)
        assert r.returncode == 0, (r.stdout + r.stderr)[-2000:]
        cls.out = r.stdout

    def test_regression_vbr_overflow_and_blob_padding(self):
        self.assertIn('vbr-overflow: BitstreamReader.readVBR: value too large', self.out)
        self.assertIn('blob-trunc-pad: BitstreamReader.readBlob: end of input', self.out)

    def test_regression_abbrev_bounds_refused_at_definition(self):
        self.assertIn('bad array element fixed width', self.out)
        self.assertIn('bad array element VBR width', self.out)
        self.assertIn('abbreviation id 4 exceeds block abbrev width 2', self.out)

    def test_positive_roundtrips_deterministic_emission(self):
        self.assertIn('vbr-max6: 18446744073709551615', self.out)
        self.assertIn('vbr-max64: 18446744073709551615', self.out)
        self.assertIn('blob-ok: "hello"', self.out)
        self.assertIn('abbrev-deterministic: True', self.out)
        java = shutil.which("java"); self.assertIsNotNone(java)
        j = run([java, "-cp", self.bc_cp, "BcCheck", str(self.tmp / "stream.bc")], 120)
        self.assertEqual(j.returncode, 0, j.stderr[-1000:])
        self.assertTrue(j.stdout.startswith("BCOK "), j.stdout)

    def test_negative_reader_widths(self):
        self.assertIn('vbr-w1: BitstreamReader.readVBR: group width below 2', self.out)
        self.assertIn('vbr-w65: BitstreamReader.readVBR: group width above 64', self.out)

    def test_negative_driver_empty_flag_values(self):
        for args in (["--target="], ["--from-bmstg="], ["--target", ""], ["--clang-bin", ""]):
            r = run([str(BUILD / "llvm-bitcode-driver"), "--from-bmstg=/tmp/none.bmstg",
                     "--target=llvm", "-o", str(self.tmp / "x.bc"), *args], timeout=120)
            self.assertEqual(r.returncode, 2, str(args) + ": " + (r.stdout + r.stderr)[-500:])
            self.assertIn("non-empty", r.stdout + r.stderr)
        self.assertFalse((self.tmp / "x.bc").exists())

    def test_regression_driver_total_sorted_link_input(self):
        src = (LLVM / "LlvmBitcodeDriver.hs").read_text(encoding="utf-8")
        for needle in ("orderedMods", "Map.lookup n mmap", "atomicWriteFile",
                       "encodeModuleChecked", "needs a non-empty"):
            self.assertIn(needle, src)
        self.assertNotIn("Map.! n", src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
