#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Production continuation evaluated-Con triad (-O1): a second case
on the outer case binder lowers in the post-pop return-continuation
remainder, where the evaluated hit needs no loop backedge.

Regression: ``case r of whole@(Box90 w) -> case whole of Box90 w2
-> w2 + w + 1`` prints its exact total behind a valid guarded
``unwrapIfCon`` data window in a continuation method (a
``Fiber.popR`` consume precedes the window in the same method and
no bounded-tail backedge follows it -- not a loop guard), with the
``enterForCaseReturn`` fallback retained.  Pre-fix the remainder
always declined and no such window existed.

Positive (+): a default-only inner case (``case whole of b ->
unbox90 b``) keeps its guarded default window, and an unboxed
field bound by the outer case stays live across a nested case
whose scrutinee thunk bounces (``w + v + w`` with a settled and
with a thunk scrutinee), all exact.

Negative (-): a Pap scrutinee reaching a kept default hit (the
partial application is applied only through the fallback), a
wrong-tag Con at a kept data hit, a never-demanded bottom field,
and caught bottoms for the wrong-tag and outer scrutinees keep
exact fallback behavior and output.  Every unwrap window in the
class must validate as a continuation data or default window.

Each source is compiled by the installed unified ghc, run under
-Xverify:all on both pinned JVMs, and compared byte-exactly with
the pinned native oracle and an independently computed total.

The added witnesses force two independent arguments in order. A
polymorphic first argument requires a continuation. The second is
either an Int with a single word field or an unknown lifted type.
OPAQUE preserves these entry points through worker/wrapper at -O1.
"""
import os
import re
import unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)
from tests.foundation import test_goal0037_production_settled_loop_triad as settled

ROOT = Path(__file__).resolve().parents[2]
WITNESSES = """
{-# OPAQUE surviveData90 #-}
surviveData90 :: a -> Int -> Int#
surviveData90 r s = r `seq` case s of I# w -> w +# 1#
{-# OPAQUE surviveDef90 #-}
surviveDef90 :: a -> b -> c -> c
surviveDef90 r s result = r `seq` s `seq` result
"""

REGRESSION = """{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts (Int(I#), Int#, (+#))
import Data.Int (Int64)
data Box90 = Box90 Int64
{-# NOINLINE contData90 #-}
contData90 :: Box90 -> Int64
contData90 r = case r of
  whole@(Box90 w) -> case whole of
    Box90 w2 -> w2 + w + 1
""" + WITNESSES + """main :: IO ()
main = do
  print (contData90 (Box90 41))
  print (I# (surviveData90 (Box90 41) 42))
  print (surviveDef90 (Box90 40) (Box90 2) (42 :: Int64))
"""

POSITIVE = """{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts (Int(I#), Int#, (+#))
import Data.Int (Int64)
data Box90 = Box90 Int64
{-# NOINLINE unbox90 #-}
unbox90 :: Box90 -> Int64
unbox90 b = case b of Box90 w -> w
{-# NOINLINE contDef90 #-}
contDef90 :: Box90 -> Int64
contDef90 r = case r of
  whole@(Box90 _) -> case whole of
    b -> unbox90 b
{-# NOINLINE mkBox90 #-}
mkBox90 :: Int64 -> Int64 -> Box90
mkBox90 a b = Box90 (a + b)
{-# NOINLINE nested90 #-}
nested90 :: Box90 -> Box90 -> Int64
nested90 x y = case x of
  Box90 w -> case y of
    Box90 v -> w + v + w
""" + WITNESSES + """main :: IO ()
main = do
  print (contDef90 (Box90 41))
  print (nested90 (Box90 10) (Box90 12))
  print (nested90 (Box90 10) (mkBox90 5 7))
  print (I# (surviveData90 (Box90 41) 42))
  print (surviveDef90 (Box90 40) (Box90 2) (42 :: Int64))
"""

NEGATIVE = """{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts (Int(I#), Int#, (+#))
import Control.Exception (SomeException, evaluate, try)
import Data.Int (Int64)
data Box90 = Box90 Int64
data Wrap90 = MkA Int64 | MkB Int64
{-# NOINLINE mkBox90 #-}
mkBox90 :: Int64 -> Int64 -> Box90
mkBox90 a b = Box90 (a + b)
{-# NOINLINE applyBox90 #-}
applyBox90 :: (Int64 -> Box90) -> Int64 -> Int64
applyBox90 h w = case h 22 of
  Box90 v -> w + v
{-# NOINLINE papDef90 #-}
papDef90 :: Box90 -> (Int64 -> Box90) -> Int64
papDef90 x g = case x of
  Box90 w -> case g of
    h -> applyBox90 h w
{-# NOINLINE contWrong90 #-}
contWrong90 :: Wrap90 -> Int64
contWrong90 r = case r of
  whole -> case whole of
    MkA w -> w + 1
{-# NOINLINE lazy90 #-}
lazy90 :: Box90 -> Int64
lazy90 r = case r of
  whole@(Box90 _) -> case whole of
    Box90 _ -> 7
{-# NOINLINE contData90 #-}
contData90 :: Box90 -> Int64
contData90 r = case r of
  whole@(Box90 w) -> case whole of
    Box90 w2 -> w2 + w + 1
""" + WITNESSES + """main :: IO ()
main = do
  print (papDef90 (Box90 10) (mkBox90 20))
  print (contWrong90 (MkA 41))
  print (lazy90 (Box90 (error "cont90-field-bottom")))
  r1 <- try (evaluate (contWrong90 (MkB 3))) :: IO (Either SomeException Int64)
  case r1 of
    Left _ -> putStrLn "caught90-wrongtag"
    Right v -> print v
  r2 <- try (evaluate (contData90 (error "cont90-box-bottom"))) :: IO (Either SomeException Int64)
  case r2 of
    Left _ -> putStrLn "caught90-bottom"
    Right v -> print v
  print (I# (surviveData90 (Box90 41) 42))
  print (surviveDef90 (Box90 40) (Box90 2) (42 :: Int64))
"""


class ProductionContEvalTriadTest(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)

    def _boot_jar(self):
        for var in ("GHC_JVM_TESTSUITE_BOOT_JAR",
                    "GHC_JVM_PRODUCTION_BOOT_JAR"):
            cand = Path(os.environ.get(var, ""))
            if cand.is_file():
                return cand
        cand = ROOT / ".build/boot-archive/boot-archive.jar"
        if cand.is_file():
            return cand
        self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the combined "
                      "production archive")

    def build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self._boot_jar()), "--entry", "main",
                "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar", land

    def run_vm(self, java, jar):
        cmd = [str(java), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(jar)]
        return self.run_program(cmd)

    def check(self, name, src, expected):
        jar, land = self.build(name, src)
        for java in self.vms:
            r = self.run_vm(java, jar)
            self.assertEqual((r.returncode, r.stdout, r.stderr),
                             (0, expected, b""), f"{java}: {r.stderr[-1000:]!r}")
        native = land / "native_app"
        res = self._run_native(land, native)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual((res.stdout, res.stderr), (expected, b""))
        return jar, land

    def _run_native(self, land, native):
        import subprocess
        comp = subprocess.run(
            [str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
            cwd=land, timeout=300, capture_output=True,
            env=dict(os.environ))
        self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
        self.assertTrue(native.is_file())
        return self.run_program([str(native)])

    _javap_lines = settled.SettledLoopTriadTest.javap_lines

    @staticmethod
    def _fallback_ok(seg, fb, orig):
        slot = settled.SettledLoopTriadTest._slot
        addr = settled.SettledLoopTriadTest._addr
        fbidx = next((k for k, op in enumerate(seg) if addr(op) == fb), None)
        if fbidx is None:
            return False
        for k in range(fbidx, min(fbidx + 40, len(seg))):
            if "enterForCaseReturn" in seg[k]:
                return (any(slot(seg[j], "aload") == orig
                            for j in range(max(fbidx, k - 3), k))
                        and not any(slot(seg[j], "astore") == orig
                                    for j in range(fbidx, k)))
        return False

    @staticmethod
    def _gate_ok(seg, i, fb):
        target = settled.SettledLoopTriadTest._target
        gate = [(i - 13, r"Fiber\.raised", False),
                (i - 12, r"\bifnonnull\b", True),
                (i - 10, r"Fiber\.debugStepping", False),
                (i - 9, r"\bifne\b", True),
                (i - 7, r"Fiber\.pollFlags", False),
                (i - 5, r"\bif_icmpne\b", True),
                (i - 3, r"directForceGateClosed", False),
                (i - 2, r"\bifne\b", True)]
        return all(re.search(pat, seg[k]) and (not need or target(seg[k]) == fb)
                   for k, pat, need in gate)

    @classmethod
    def _default_window(cls, seg, i):
        # Gate, unwrap into a fresh slot, instanceof Con, then the
        # arm; every leg targets the one fallback that reloads the
        # original slot into enterForCaseReturn.  No tag sequence.
        slot = settled.SettledLoopTriadTest._slot
        target = settled.SettledLoopTriadTest._target
        if i < 14 or i + 4 >= len(seg):
            return False
        orig, proj = slot(seg[i - 1], "aload"), slot(seg[i + 1], "astore")
        if orig is None or proj is None or orig == proj:
            return False
        if slot(seg[i + 2], "aload") != proj:
            return False
        if "instanceof" not in seg[i + 3] or "ghcjvm/rts/Con" not in seg[i + 3]:
            return False
        if not re.search(r"\bifeq\b", seg[i + 4]):
            return False
        fb = target(seg[i + 4])
        return (fb is not None and cls._gate_ok(seg, i, fb)
                and cls._fallback_ok(seg, fb, orig))

    @staticmethod
    def _is_continuation(seg, i):
        # Post-pop remainder, not a loop guard: the continuation
        # marker consume (Fiber.popR) precedes the window in this
        # method, and no bounded-tail entry is followed by a
        # backward goto to at/before the gate head.
        if not any("Fiber.popR" in ln for ln in seg[:i]):
            return False
        addr = settled.SettledLoopTriadTest._addr
        head = addr(seg[i - 14]) if i >= 14 else None
        for k in range(i + 1, len(seg)):
            if "tryEnterBoundedTail" in seg[k]:
                for ln in seg[k:]:
                    m = re.match(r"(\d+):\s+goto\s+(\d+)\b", ln)
                    if (m and head is not None
                            and int(m.group(2)) < int(m.group(1))
                            and int(m.group(2)) <= head):
                        return False
                break
        return True

    @classmethod
    def _cont_windows(cls, lines):
        # (data, default, total, invalid) over every unwrap window:
        # each must validate as a continuation window of its kind.
        data = default = total = invalid = 0
        for seg in settled.SettledLoopTriadTest._segments(lines):
            for i, ln in enumerate(seg):
                if "unwrapIfCon" not in ln or "invokestatic" not in ln:
                    continue
                total += 1
                if settled.SettledLoopTriadTest._window(seg, i)[0]:
                    if cls._is_continuation(seg, i):
                        data += 1
                    else:
                        invalid += 1
                elif cls._default_window(seg, i):
                    if cls._is_continuation(seg, i):
                        default += 1
                    else:
                        invalid += 1
                else:
                    invalid += 1
        return data, default, total, invalid

    def assert_cont_windows(self, jar, land, want_data, want_default):
        lines = self._javap_lines(jar, land)
        data, default, _total, invalid = self._cont_windows(lines)
        self.assertEqual(invalid, 0)
        self.assertGreaterEqual(data, want_data)
        self.assertGreaterEqual(default, want_default)
        self.assertTrue(any("enterForCaseReturn" in ln for ln in lines))
        return lines

    def test_regression_continuation_data_hit(self):
        jar, land = self.check("regression-cont-data", REGRESSION, b"83\n43\n42\n")
        self.assert_cont_windows(jar, land, want_data=1, want_default=0)

    def test_positive_default_hit_and_nested_bounce_liveness(self):
        jar, land = self.check("positive-cont-eval", POSITIVE,
                               b"41\n32\n32\n43\n42\n")
        self.assert_cont_windows(jar, land, want_data=1, want_default=1)

    def test_negative_pap_wrongtag_lazy_and_bottoms_exact(self):
        jar, land = self.check(
            "negative-cont-eval", NEGATIVE,
            b"52\n42\n7\ncaught90-wrongtag\ncaught90-bottom\n43\n42\n")
        self.assert_cont_windows(jar, land, want_data=1, want_default=1)


if __name__ == "__main__":
    unittest.main()
