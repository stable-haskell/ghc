#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w292-g08: AArch64 NCG frame/MOV-opt/peephole hardening (<=140 LOC).
Regression (pre-fix admitted, now refused): planFrameBytes near-2^60 counts
and near-max locals wrapped to Right 16; decodeMovU64 OR-accumulated a
duplicate MOVK half-word (exec overwrites: 2, decoder said 3); checkFrameDesc
admitted a 4128-byte frame whose locals no SUB SP encodes. Positive: exact
plans, encodable large descriptors that emit, MOV round-trips, checked
STP/LDP encoders agreeing with pinned words and fusion. Negative: duplicate/
leading/MOVN decodes, oversized plans, unencodable locals, wrapping offsets,
over-wide registers, bad fusions all fail closed. A cached_javac Java oracle
re-simulates MOVK insert semantics and pinned STP 0xA90107E0.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CG = ROOT / "native-hs/codegen"; BUILD = ROOT / ".build/w292-g08"
HARNESS = r"""
module Main (main) where
import AArch64NcgFrame
import AArch64NcgMovOpt
import AArch64NcgPeephole
import Control.Monad (forM_)
import Data.Bits ((.|.), shiftL)
import Data.Word (Word32, Word64, Word8)
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
isL :: Either String a -> Bool; isL (Left _) = True; isL (Right _) = False
isR :: Either String a -> Bool; isR = not . isL
strW :: Word8 -> Word8 -> Int -> Word32; strW rt rn off = 0xF9000000 .|. ((fromIntegral (off `div` 8)) `shiftL` 10) .|. ((fromIntegral rn) `shiftL` 5) .|. fromIntegral rt
ldrW :: Word8 -> Word8 -> Int -> Word32; ldrW rt rn off = 0xF9400000 .|. ((fromIntegral (off `div` 8)) `shiftL` 10) .|. ((fromIntegral rn) `shiftL` 5) .|. fromIntegral rt
vals :: [Word64]
vals = [0, 1, 0x10000, 0x123456789ABCDEF0, 0xFFFFFFFFFFFFFFFF, 0xFF00000000000000]
dupHw :: [Word32]
dupHw = [0xD2800020, 0xF2800040]
dupHwLate :: [Word32]
dupHwLate = [0xD2800020, 0xF2A00020, 0xF2A00020]
corpus :: [[Word32]]
corpus = [[strW 0 31 16, strW 1 31 24], [ldrW 2 31 32, ldrW 3 31 40], [0xAA0003E0], [strW 0 31 16, 0x910003FD]]
checks :: [(String, Bool)]
checks =
  [ ("r-plan-overflow", isL (planFrameBytes 1152921504606846976 0 0) && isL (planFrameBytes 9223372036854775807 0 0) && isL (planFrameBytes 1 0 4294967280))
  , ("r-dup-hw-decode", isL (decodeMovU64 dupHw) && isL (decodeMovU64 dupHwLate))
  , ("r-desc-unencodable-locals", isL (checkFrameDesc (FrameDesc 4128 [] [] False)))
  , ("r-checked-wrap", isL (encStpOff64Checked 0 1 31 512) && isL (encLdpOff64Checked 2 3 31 (-520)) && isL (encStpOff64Checked 0 1 31 9) && isL (encStpOff64Checked 32 1 31 16))
  , ("p-plan-exact", planFrameBytes 2 1 0 == Right 64 && planFrameBytes 0 0 17 == Right 48 && planFrameBytes 0 0 4080 == Right 4096)
  , ("p-desc-emits", isR (checkFrameDesc (FrameDesc 4112 [] [] False)) && isR (emitPrologue (FrameDesc 4112 [] [] False)) && isR (checkFrameDesc (FrameDesc 4128 [(19, 20)] [] False)))
  , ("p-mov-roundtrip", all (\v -> decodeMovU64 (movU64Words 5 v) == Right v && decodeMovU64 (legacyMovU64Words 5 v) == Right v && movU64WordCount v == length (movU64Words 5 v)) vals)
  , ("p-checked-agree", all (\off -> encStpOff64Checked 0 1 31 off == Right (encStpOff64 0 1 31 off) && encLdpOff64Checked 2 3 31 off == Right (encLdpOff64 2 3 31 off)) [-512, 0, 16, 496, 504])
  , ("p-fuse-checked", fuseStpPair (strW 0 31 16) (strW 1 31 24) == encStpOff64Checked 0 1 31 16 && fuseLdpPair (ldrW 2 31 32) (ldrW 3 31 40) == encLdpOff64Checked 2 3 31 32)
  , ("p-peephole-agree", all (\ws -> peepholeWords (peepholeWords ws) == peepholeWords ws && peepholeSavings ws == length ws - length (peepholeWords ws)) corpus)
  , ("n-decode", isL (decodeMovU64 []) && isL (decodeMovU64 [0xF2A00020]) && isL (decodeMovU64 [0xD2800020, 0xD2A00020]) && isL (decodeMovU64 [0x92800020]) && isL (decodeMovU64 [0xD503201F]))
  , ("n-plan", isL (planFrameBytes (-1) 0 0) && isL (planFrameBytes 0 (-1) 0) && isL (planFrameBytes 0 0 4294967295) && isL (planFrameBytes 0 0 16777200))
  , ("n-desc", isL (checkFrameDesc (FrameDesc 16 [(19, 20)] [] False)) && isL (checkFrameDesc (FrameDesc 48 [(20, 19)] [] False)) && isL (checkFrameDesc (FrameDesc 4128 [(20, 19)] [] False)))
  , ("n-fuse", isL (fuseStpPair (ldrW 0 31 16) (ldrW 1 31 24)) && isL (fuseStpPair (strW 0 31 16) (strW 0 31 24)) && isL (fuseLdpPair (strW 2 31 16) (strW 3 31 24)) && isL (encLdpOff64Checked 2 3 32 16))
  ]
u64 :: Either String Word64 -> String; u64 (Right v) = show v; u64 (Left _) = "L"
u32 :: Either String Word32 -> String; u32 (Right v) = show v; u32 (Left _) = "L"
emitWords :: String
emitWords = unlines ([u64 (decodeMovU64 (movU64Words 5 v)) | v <- vals] ++ [u32 (encStpOff64Checked 0 1 31 16), u32 (encLdpOff64Checked 2 3 31 32)] ++ [u32 (fmap fromIntegral (planFrameBytes 2 1 0)), u32 (fmap fromIntegral (planFrameBytes 1152921504606846976 0 0)), u64 (decodeMovU64 dupHw)])
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["emitwords", p] -> writeFile p emitWords
    ["all"] -> do
      forM_ checks $ \(n, okv) -> if okv then pure () else hPutStrLn stderr ("FAIL " ++ n)
      if all snd checks then putStrLn ("ALL-OK " ++ show (length checks)) else exitFailure
    _ -> hPutStrLn stderr "usage" >> exitFailure
"""
JAVA = r"""
import java.nio.file.*;
import java.util.*;
public class WordCheck {
  static long simMove(List<Long> ws) {
    long v = 0; boolean first = true;
    for (long w : ws) {
      int opc = (int) ((w >>> 29) & 3); int hw = (int) ((w >>> 21) & 3);
      long imm = (w >>> 5) & 0xFFFF;
      if (first) { if (opc != 2) throw new AssertionError("no movz"); v = imm << (16 * hw); first = false; }
      else if (opc == 3) v = (v & ~(0xFFFFL << (16 * hw))) | (imm << (16 * hw));
      else throw new AssertionError("bad opc");
    }
    return v;
  }
  static long movSeq(long r, long v) {
    List<Long> ws = new ArrayList<>(); boolean placed = false;
    for (int k = 0; k < 4; k++) {
      long h = (v >>> (16 * k)) & 0xFFFF;
      if (h != 0 && !placed) { ws.add(0xD2800000L | ((long) k << 21) | (h << 5) | r); placed = true; }
      else if (h != 0) ws.add(0xF2800000L | ((long) k << 21) | (h << 5) | r);
    }
    if (!placed) ws.add(0xD2800000L | r);
    return simMove(ws);
  }
  public static void main(String[] a) throws Exception {
    var ls = Files.readAllLines(Path.of(a[0]));
    long[] vals = {0L, 1L, 0x10000L, 0x123456789ABCDEF0L, -1L, 0xFF00000000000000L};
    for (int i = 0; i < vals.length; i++)
      if (Long.parseUnsignedLong(ls.get(i)) != movSeq(5, vals[i])) throw new AssertionError("mov " + i);
    if (Long.parseLong(ls.get(6)) != 0xA90107E0L) throw new AssertionError("stp word");
    if (Long.parseLong(ls.get(7)) != 0xA9420FE2L) throw new AssertionError("ldp word");
    if (!ls.get(8).equals("64") || !ls.get(9).equals("L") || !ls.get(10).equals("L")) throw new AssertionError("plan/dup lines");
    System.out.println("JAVA-OK");
  }
}
"""
def run(cmd, timeout=600): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
class Aarch64NcgPeepholeW292Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w292-g08-"))
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        (cls.tmp / "WordCheck.java").write_text(JAVA, encoding="utf-8")
        cls.java_cp = Path(cached_javac([cls.tmp / "WordCheck.java"]))
        ghc = shutil.which("ghc"); assert ghc, "ghc not found"
        BUILD.mkdir(parents=True, exist_ok=True)
        r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wmissing-export-lists", "-threaded", f"-i{CG}", "-main-is", "Main", str(cls.tmp / "Harness.hs"), "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")], timeout=900)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        cls.bin = BUILD / "harness"
    def test_regression_previously_admitted_now_refused(self):
        r = run([str(self.bin), "all"], timeout=300); self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("ALL-OK 14", r.stdout)  # r-*/p-*/n-* legs: overflow plans, dup-hw decode, unencodable locals, wrapping encoders
    def test_positive_words_and_java_oracle(self):
        words = self.tmp / "words.txt"
        self.assertEqual(run([str(self.bin), "emitwords", str(words)]).returncode, 0)
        java = shutil.which("java"); self.assertTrue(java, "java not found")
        j = run([java, "-cp", str(self.java_cp), "WordCheck", str(words)])
        self.assertEqual((j.returncode, j.stdout.strip()), (0, "JAVA-OK"), j.stderr)
    def test_negative_fail_closed_and_hygiene(self):
        r = run([str(self.bin), "all"], timeout=300); self.assertEqual(r.returncode, 0, r.stderr)
        self.assertTrue(r.stdout.startswith("ALL-OK "), r.stdout)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
