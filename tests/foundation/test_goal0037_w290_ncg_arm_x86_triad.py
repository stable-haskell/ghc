#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w290-g04: A64/x86-64 atom stack + callee-saved gates (<=140 LOC).
Regression (pre-fix probe, all admitted): checkArmSlotOffsets [296]/[288,296]
aliasing tmpSlot (and [64]/[72] prim-scratch), checkX86SlotOffsets [-296]/
[-288]/[-280,-288] aliasing tmp/prim cells and [-64] in staging; unchecked
callee-saved allocation (X19/X28, RBX/R15). Positive: total A64 register-class
boundaries, allocatable X0-X18 / held caller-saved regs, valid user-window
runs ([80..280] / [-72..-272]) and 8-lane staging, frame/reg-table layouts.
Negative: X29/X30/X31/X32, R12-R15/RBP/RSP held regs, gapped/reversed/escaping
runs, 27-slot plans and 9-lane staging all fail closed. A cached_javac Java
oracle independently verifies the emitted 26-slot spill plans are disjoint
from every scratch cell.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CG = ROOT / "native-hs/codegen"; BUILD = ROOT / ".build/w290-g04"
HARNESS = r"""
module Main (main) where
import Arm64MstgCodegen (A64RegClass (..), a64RegClass, a64CalleeSavedRegs, checkA64AllocatableReg, checkA64ScratchReg)
import Control.Monad (forM_)
import Data.List (intercalate)
import MstgToArm64Atoms (checkArmFrameLayout, checkArmSlotOffsets, checkArmStagingCount, planArmSpillRun)
import MstgToX86_64Atoms (checkX86FrameLayout, checkX86HeldReg, checkX86RegTables, checkX86SlotOffsets, checkX86StagingCount, planX86SpillRun, x86CalleeSavedRegs, x86PrimScratchRegs)
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import X86_64BinaryEncode (Reg (..))
isL :: Either String a -> Bool
isL (Left _) = True; isL (Right _) = False
isR :: Either String a -> Bool
isR = not . isL
eitherStr :: Either String a -> String
eitherStr (Left e) = e; eitherStr (Right _) = ""
ok' :: Either String a -> Bool
ok' = isR
armRun :: [Int] -> Bool
armRun = ok' . checkArmSlotOffsets "spill-slot"
x86Run :: [Int] -> Bool
x86Run = ok' . checkX86SlotOffsets "spill-slot"
checks :: [(String, Bool)]
checks =
  [ ("r-arm-tmp-alias", not (armRun [296]) && not (armRun [288, 296]) && "tmpSlot" `contains` eitherStr (checkArmSlotOffsets "s" [296]))
  , ("r-arm-prim-alias", not (armRun [64]) && not (armRun [72]) && not (armRun [56, 64]))
  , ("r-x86-tmp-prim-alias", not (x86Run [-296]) && not (x86Run [-288]) && not (x86Run [-280, -288]))
  , ("r-x86-staging-alias", not (x86Run [-64]) && not (x86Run [-8, -16]))
  , ("r-callee-held-unchecked", isL (checkA64AllocatableReg 19) && isL (checkA64AllocatableReg 28) && isL (checkX86HeldReg RBX) && isL (checkX86HeldReg R15))
  , ("p-a64-classes", a64RegClass 0 == Just A64ArgReg && a64RegClass 7 == Just A64ArgReg && a64RegClass 8 == Just A64ScratchReg && a64RegClass 18 == Just A64ScratchReg && a64RegClass 19 == Just A64CalleeSavedReg && a64RegClass 27 == Just A64CalleeSavedReg && a64RegClass 28 == Just A64ArenaReg && a64RegClass 29 == Just A64FrameReg && a64RegClass 30 == Just A64LinkReg && a64RegClass 31 == Just A64ZeroReg && a64RegClass 32 == Nothing)
  , ("p-a64-allocatable", ok' (checkA64AllocatableReg 0) && ok' (checkA64AllocatableReg 18) && ok' (checkA64ScratchReg 8) && ok' (checkA64ScratchReg 18) && a64CalleeSavedRegs == [19 .. 28])
  , ("p-arm-runs", armRun [80] && armRun [80, 88] && armRun [272, 280] && fmap length (planArmSpillRun 80 26) == Right 26 && planArmSpillRun 80 2 == Right [80, 88])
  , ("p-arm-layout-staging", isR checkArmFrameLayout && ok' (checkArmStagingCount 0) && ok' (checkArmStagingCount 8))
  , ("p-x86-held-prim", ok' (checkX86HeldReg RAX) && ok' (checkX86HeldReg R10) && ok' (checkX86HeldReg R11) && x86PrimScratchRegs == [RAX, R10, R11])
  , ("p-x86-callee-list", all (`elem` x86CalleeSavedRegs) [RBX, RBP, R12, R13, R14, R15] && not (RAX `elem` x86CalleeSavedRegs))
  , ("p-x86-runs", x86Run [-72] && x86Run [-72, -80] && x86Run [-272] && fmap length (planX86SpillRun 0 26) == Right 26 && planX86SpillRun 25 1 == Right [-272])
  , ("p-x86-layout", isR checkX86FrameLayout && isR checkX86RegTables && ok' (checkX86StagingCount 8))
  , ("n-a64-regs", all isL [checkA64AllocatableReg 29, checkA64AllocatableReg 30, checkA64AllocatableReg 31, checkA64AllocatableReg 32, checkA64ScratchReg 0, checkA64ScratchReg 19, checkA64ScratchReg 31])
  , ("n-arm-runs", not (armRun [80, 96]) && not (armRun [88, 80]) && not (armRun [-8]) && isL (planArmSpillRun 80 27) && isL (planArmSpillRun 80 (-1)) && isL (planArmSpillRun 72 1))
  , ("n-arm-staging", isL (checkArmStagingCount 9) && isL (checkArmStagingCount (-1)))
  , ("n-x86-regs", all isL [checkX86HeldReg R12, checkX86HeldReg R13, checkX86HeldReg R14, checkX86HeldReg RBP, checkX86HeldReg RSP])
  , ("n-x86-runs", not (x86Run [-72, -88]) && not (x86Run [-80, -72]) && not (x86Run [8]) && isL (planX86SpillRun 0 27) && isL (planX86SpillRun 25 2) && isL (planX86SpillRun (-1) 1))
  , ("n-x86-staging", isL (checkX86StagingCount 9) && isL (checkX86StagingCount (-1)))
  ]
contains :: String -> String -> Bool
contains needle hay = any (needle `isPrefixOf'`) (tails' hay) where
  isPrefixOf' [] _ = True; isPrefixOf' (x:xs) (y:ys) = x == y && isPrefixOf' xs ys; isPrefixOf' _ [] = False
  tails' [] = [[]]; tails' s@(_:r) = s : tails' r
shown :: Either String [Int] -> String
shown (Right xs) = intercalate "," (map show xs); shown (Left _) = ""
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["emitplan", p] -> writeFile p ("arm:" ++ shown (planArmSpillRun 80 26) ++ "\nx86:" ++ shown (planX86SpillRun 0 26) ++ "\n")
    ["all"] -> do
      forM_ checks $ \(n, okv) -> if okv then pure () else hPutStrLn stderr ("FAIL " ++ n)
      if all snd checks then putStrLn ("ALL-OK " ++ show (length checks)) else exitFailure
    _ -> hPutStrLn stderr "usage" >> exitFailure
"""
JAVA = r"""
import java.nio.file.*;
import java.util.*;
public class PlanCheck {
  static List<Integer> lane(String line, String tag) {
    if (!line.startsWith(tag)) throw new AssertionError("tag " + line);
    var out = new ArrayList<Integer>();
    for (String s : line.substring(tag.length()).split(",")) out.add(Integer.valueOf(s));
    return out;
  }
  public static void main(String[] a) throws Exception {
    var lines = Files.readAllLines(Path.of(a[0]));
    var arm = lane(lines.get(0), "arm:"); var x86 = lane(lines.get(1), "x86:");
    if (arm.size() != 26 || x86.size() != 26) throw new AssertionError("count");
    for (int i = 0; i < 26; i++) {
      if (arm.get(i) != 80 + 8 * i) throw new AssertionError("arm step " + i);
      if (x86.get(i) != -72 - 8 * i) throw new AssertionError("x86 step " + i);
      if (arm.get(i) == 296 || arm.get(i) == 64 || arm.get(i) == 72) throw new AssertionError("arm alias");
      if (x86.get(i) == -296 || x86.get(i) == -288) throw new AssertionError("x86 alias");
    }
    System.out.println("JAVA-OK");
  }
}
"""
def run(cmd, timeout=600): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
class NcgArmX86W290Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w290-g04-"))
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        (cls.tmp / "PlanCheck.java").write_text(JAVA, encoding="utf-8")
        cls.java_cp = Path(cached_javac([cls.tmp / "PlanCheck.java"]))
        ghc = shutil.which("ghc"); assert ghc, "ghc not found"
        BUILD.mkdir(parents=True, exist_ok=True)
        r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wmissing-export-lists", "-threaded", f"-i{CG}", f"-i{ROOT / 'native-hs/mstg'}", f"-i{ROOT / 'native-hs/jstg'}", "-main-is", "Main", str(cls.tmp / "Harness.hs"), "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")], timeout=900)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        cls.bin = BUILD / "harness"
    def test_regression_previously_admitted_now_refused(self):
        r = run([str(self.bin), "all"], timeout=300); self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("ALL-OK 19", r.stdout)  # r-*/p-*/n-* legs incl. tmp/prim alias + callee-held refusals
    def test_positive_spill_plans_and_java_oracle(self):
        plan = self.tmp / "plan.txt"
        self.assertEqual(run([str(self.bin), "emitplan", str(plan)]).returncode, 0)
        java = shutil.which("java"); self.assertTrue(java, "java not found")
        j = run([java, "-cp", str(self.java_cp), "PlanCheck", str(plan)])
        self.assertEqual((j.returncode, j.stdout.strip()), (0, "JAVA-OK"), j.stderr)
    def test_negative_corrupt_inputs_fail_closed_and_hygiene(self):
        r = run([str(self.bin), "all"], timeout=300); self.assertEqual(r.returncode, 0, r.stderr)
        self.assertTrue(r.stdout.startswith("ALL-OK "), r.stdout)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
