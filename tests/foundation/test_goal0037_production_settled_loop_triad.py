#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Production settled-loop triad (-O1): the measured captured
Int64 tail-sum loop carries its settled case projections
inline. Every ``Thunk.unwrapIfCon`` window in the class must
show, in exact javap order, the full scheduler gate
(``raised`` / ``debugStepping`` / ``pollFlags == 0`` /
``directForceGateClosed``) immediately before the projection,
then ``instanceof Con`` and the exact tag sequence
(``checkcast`` / ``Con.info`` / ``Info.tag`` / ``if_icmpne``),
with every leg branching to that window's one common fallback
target, whose block reloads the original scrutinee slot into
``enterForCaseReturn`` with no intervening store to it. At
least one window must additionally be a real guarded
backedge: a ``tryEnterBoundedTail`` after its tag test and a
later backward ``goto`` to the gate head or before it -- not
any backward ``goto`` elsewhere in the method.

Regression: the unmodified measured captured-Int64 loop source
prints its exact total behind such a window (absent in the
prior no-unwrap disassembly, which showed the raw-slot guard).

Positive (+): the same loop at other bounds plus a shared
thunk box cased twice through a ``NOINLINE`` unboxer print
exact results behind the same all-windows checks.

Negative (-): descending guard, triple nested unboxing,
partial ``quot``, a caught bottom and a bottom box cased
through a variable scrutinee keep exact fallback behavior
and output, and the whole non-loop class emits no unwrap
window at all (transactional decline).
"""
import os
import re
import subprocess
import unittest
import zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

REGRESSION = """module Main where
import Data.Bits (xor, (.&.))
import Data.Int (Int64)
{-# NOINLINE tailSum73 #-}
tailSum73 :: Int -> Int -> Int
tailSum73 n seed = fromIntegral (go 0 1 .&. 0x7fffffff)
  where
    s = fromIntegral seed :: Int64
    nn = fromIntegral n :: Int64
    go !acc !i
      | i > nn = acc
      | otherwise = go (acc + (i `xor` s)) (i + 1)
main :: IO ()
main = print (tailSum73 5 250)
"""

POSITIVE = """module Main where
import Data.Bits (xor)
import Data.Int (Int64)
data Box73 = Box73 Int64
{-# NOINLINE sum73 #-}
sum73 :: Int -> Int -> Int64
sum73 n seed = go 0 1
  where
    s = fromIntegral seed :: Int64
    nn = fromIntegral n :: Int64
    go !acc !i
      | i > nn = acc
      | otherwise = go (acc + (i `xor` s)) (i + 1)
{-# NOINLINE unbox73 #-}
unbox73 :: Box73 -> Int64
unbox73 x = case x of Box73 w -> w + 1
{-# NOINLINE mkBox73 #-}
mkBox73 :: Box73
mkBox73 = Box73 41
main :: IO ()
main = do
  print (sum73 4 100)
  let b = mkBox73
  print (unbox73 b)
  print (unbox73 b)
"""

NEGATIVE = """module Main where
import Control.Exception (SomeException, evaluate, try)
import Data.Int (Int64)
data Box73 = Box73 Int64
{-# NOINLINE guarded73 #-}
guarded73 :: Int -> Int -> Int
guarded73 !acc !i
  | i <= 0 = acc
  | otherwise = guarded73 (acc + i) (i - 1)
{-# NOINLINE nested73 #-}
nested73 :: Box73 -> Box73 -> Box73 -> Int64
nested73 a b c = case a of
  Box73 x -> case b of
    Box73 y -> case c of
      Box73 z -> x + y + z
{-# NOINLINE div73 #-}
div73 :: Int64 -> Int64
div73 w | w `quot` 2 > 2 = w | otherwise = w + 1
{-# NOINLINE unbox73 #-}
unbox73 :: Box73 -> Int64
unbox73 x = case x of Box73 w -> w + 1
{-# NOINLINE bottom73 #-}
bottom73 :: Box73
bottom73 = error "evalcon73-box-bottom"
main :: IO ()
main = do
  print (guarded73 0 3)
  print (nested73 (Box73 10) (Box73 20) (Box73 12))
  print (div73 10)
  print (div73 3)
  r <- try (evaluate (guarded73 0 (error "evalcon73-bottom"))) :: IO (Either SomeException Int)
  case r of
    Left _ -> putStrLn "caught73-bottom"
    Right v -> print v
  r2 <- try (evaluate (unbox73 bottom73)) :: IO (Either SomeException Int64)
  case r2 of
    Left _ -> putStrLn "caught73-box-bottom"
    Right v -> print v
"""


# Alternating heap parameters must not reuse the previous projection.
SWAP = """module Main where
import Data.Int (Int64)
{-# NOINLINE alternating #-}
alternating :: Int -> Int64 -> Int64 -> Int64
alternating n a b = go n 0 a b
  where
    go !i !acc x y
      | i <= 0 = acc
      | otherwise = go (i - 1) (acc + x) y x
main :: IO ()
main = do
  print (alternating 10001 8 19)
  print (alternating 1 42 (error "unused"))
"""


class BranchAddressTest(unittest.TestCase):
    def test_regression_ifnull_lands_at_guard(self):
        self.assertEqual(SettledLoopTriadTest._target("59: ifnull        94"),
                         SettledLoopTriadTest._addr("94: aload_1"))

    def test_positive_goto_lands_after_tag(self):
        self.assertEqual(SettledLoopTriadTest._target("91: goto          157"),
                         SettledLoopTriadTest._addr("157: lload         4"))

    def test_negative_misdirected_or_missing_target(self):
        target = SettledLoopTriadTest._target
        self.assertNotEqual(target("91: goto 154"),
                            SettledLoopTriadTest._addr("157: lload 4"))
        self.assertIsNone(target("91: goto"))


class SettledLoopTriadTest(InstalledCompilerFixture):
    def build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file():
            self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the combined production archive")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", boot, "--entry", "main", "-o", "app.jar",
                "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar", land

    def check(self, name, src, expected_stdout):
        jar, land = self.build(name, src)
        r = self.run_jar(jar)
        self.assertEqual((r.returncode, r.stdout, r.stderr), (0, expected_stdout, b""))
        return jar, land

    def javap_lines(self, jar, land):
        clsdir = land / "cls"
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(
                z.read("hs/main/Main.class"))
        javap = self.jdk / "javap"
        res = subprocess.run(
            [str(javap), "-c", "-p", "-cp", str(clsdir), "hs.main.Main"],
            capture_output=True, text=True, timeout=120, env=self.child)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return [ln.strip() for ln in res.stdout.splitlines()]

    @staticmethod
    def _target(line):
        m = re.search(r"\b(\d+)\s*$", line.strip())
        return int(m.group(1)) if m else None

    @staticmethod
    def _slot(line, op):
        m = re.search(rf"\b{op}(?:_(\d+)|\s+(\d+))\b", line)
        return (m.group(1) or m.group(2)) if m else None

    @staticmethod
    def _segments(lines):
        segs, cur = [], []
        for ln in lines:
            if re.match(r"(public|private|protected)\b.*\(.*\);\s*$", ln):
                if cur:
                    segs.append(cur)
                cur = [ln]
            elif cur:
                cur.append(ln)
        if cur:
            segs.append(cur)
        return segs

    @staticmethod
    def _addr(line):
        m = re.match(r"(\d+):", line)
        return int(m.group(1)) if m else None

    @staticmethod
    def _window(seg, i):
        # Exact window at unwrap index i: the ordered gate legs
        # immediately before it, instanceof + exact tag sequence
        # immediately after, every leg to the one common fallback,
        # whose block reloads orig into enterForCaseReturn with no
        # intervening store to orig. Returns (valid, guarded).
        slot, target = SettledLoopTriadTest._slot, SettledLoopTriadTest._target
        if i < 14 or i + 12 >= len(seg):
            return False, False
        orig, proj = slot(seg[i - 1], "aload"), slot(seg[i + 1], "astore")
        if orig is None or proj is None or orig == proj:
            return False, False
        if slot(seg[i + 2], "aload") != proj:
            return False, False
        if "instanceof" not in seg[i + 3] or "ghcjvm/rts/Con" not in seg[i + 3]:
            return False, False
        if not re.search(r"\bifeq\b", seg[i + 4]):
            return False, False
        fb = target(seg[i + 4])
        gate = [(i - 13, r"Fiber\.raised", False),
                (i - 12, r"\bifnonnull\b", True),
                (i - 10, r"Fiber\.debugStepping", False),
                (i - 9, r"\bifne\b", True),
                (i - 7, r"Fiber\.pollFlags", False),
                (i - 5, r"\bif_icmpne\b", True),
                (i - 3, r"directForceGateClosed", False),
                (i - 2, r"\bifne\b", True)]
        if any(not re.search(pat, seg[k]) or (need and target(seg[k]) != fb)
               for k, pat, need in gate):
            return False, False
        seq = seg[i + 5:i + 13]
        tag = slot(seq[4], "istore")
        if not (slot(seq[0], "aload") == proj and "checkcast" in seq[1]
                and "ghcjvm/rts/Con" in seq[1] and "Con.info" in seq[2]
                and "Info.tag" in seq[3] and tag is not None
                and slot(seq[5], "iload") == tag
                and re.search(r"\b(iconst_\d+|bipush|ldc.*)\b", seq[6])
                and re.search(r"\bif_icmpne\b", seq[7])
                and target(seq[7]) == fb):
            return False, False
        if fb is None:
            return False, False
        fbidx = next((k for k, op in enumerate(seg)
                      if SettledLoopTriadTest._addr(op) == fb), None)
        if fbidx is None:
            return False, False
        fb_ok = False
        for k in range(fbidx, min(fbidx + 40, len(seg))):
            if "enterForCaseReturn" in seg[k]:
                fb_ok = (any(slot(seg[j], "aload") == orig
                             for j in range(max(fbidx, k - 3), k))
                         and not any(slot(seg[j], "astore") == orig
                                     for j in range(fbidx, k)))
                break
        if not fb_ok:
            return False, False
        # Real guarded backedge: bounded-tail entry after the tag
        # test, then a backward goto to the gate head or before it.
        guarded = False
        head = SettledLoopTriadTest._addr(seg[i - 14])
        for k in range(i + 13, len(seg)):
            if "tryEnterBoundedTail" in seg[k]:
                for ln in seg[k:]:
                    m = re.match(r"(\d+):\s+goto\s+(\d+)\b", ln)
                    if (m and head is not None
                            and int(m.group(2)) < int(m.group(1))
                            and int(m.group(2)) <= head):
                        guarded = True
                break
        return True, guarded

    @staticmethod
    def _windows(lines):
        # (valid, total, guarded) over every unwrap window in the
        # class: no window may hide outside a loop method.
        valid = total = guarded = 0
        for seg in SettledLoopTriadTest._segments(lines):
            for i, ln in enumerate(seg):
                if "unwrapIfCon" not in ln or "invokestatic" not in ln:
                    continue
                total += 1
                ok, grd = SettledLoopTriadTest._window(seg, i)
                valid += ok
                guarded += grd
        return valid, total, guarded

    def assert_loop_windows(self, lines):
        valid, total, guarded = self._windows(lines)
        self.assertGreaterEqual(guarded, 1)
        self.assertEqual(valid, total)
        self.assertTrue(any("enterForCaseReturn" in ln for ln in lines))

    def retained_projections(self, lines):
        # Match both scheduler gates and require the warm edge to land
        # after the tag test. Check that the granted backedge preserves
        # the projection slot and never stores the source parameter.
        count = 0
        for seg in self._segments(lines):
            for i, line in enumerate(seg):
                if "Thunk.unwrapIfCon" not in line or i < 32:
                    continue
                if not self._window(seg, i)[1]:
                    continue
                proj = self._slot(seg[i + 1], "astore")
                if self._slot(seg[i - 30], "aload") != proj:
                    continue
                if "ifnull" not in seg[i - 29]:
                    continue
                self.assertEqual(self._target(seg[i - 29]), self._addr(seg[i - 14]))
                self.assertEqual([op.split(":", 1)[1].strip() for op in seg[i-28:i-15]],
                                 [op.split(":", 1)[1].strip() for op in seg[i-14:i-1]])
                self.assertIn("goto", seg[i - 15])
                self.assertEqual(self._target(seg[i - 15]), self._addr(seg[i + 13]))
                self.assertEqual(self._slot(seg[i - 31], "astore"),
                                 self._slot(seg[i - 1], "aload"))
                src = self._slot(seg[i - 32], "aload")
                self.assertIsNotNone(src)
                writes = [self._slot(op, "astore") for op in seg]
                if src in writes:
                    # A moving reference is reinitialized on the backedge.
                    self.assertIn(proj, writes[i + 2:])
                    continue
                self.assertNotIn(proj, writes[i + 2:])
                count += 1
        return count

    def test_negative_changing_projection_swaps_and_lazy_exit(self):
        jar, land = self.check("changing-loop", SWAP, b"135008\n42\n")
        lines = self.javap_lines(jar, land)
        self.assert_loop_windows(lines)
        self.assertEqual(self.retained_projections(lines), 0)

    def test_regression_captured_int64_loop_settled_window(self):
        jar, land = self.check("regression-settled-loop", REGRESSION, b"1257\n")
        lines = self.javap_lines(jar, land)
        self.assert_loop_windows(lines)
        self.assertGreaterEqual(self.retained_projections(lines), 1)

    def test_positive_loop_and_shared_thunk_exact(self):
        jar, land = self.check("positive-settled-loop", POSITIVE, b"402\n42\n42\n")
        lines = self.javap_lines(jar, land)
        self.assert_loop_windows(lines)
        self.assertGreaterEqual(self.retained_projections(lines), 1)

    def test_negative_caught_bottom_exact_fallback(self):
        jar, land = self.check(
            "negative-settled-loop", NEGATIVE,
            b"6\n42\n10\n4\ncaught73-bottom\ncaught73-box-bottom\n")
        lines = self.javap_lines(jar, land)
        self.assertTrue(any("enterForCaseReturn" in ln for ln in lines))
        # Non-loop cases decline transactionally: no unwrap window
        # anywhere in this class, bottoms included.
        _, total, _ = self._windows(lines)
        self.assertEqual(total, 0)


if __name__ == "__main__":
    unittest.main()
