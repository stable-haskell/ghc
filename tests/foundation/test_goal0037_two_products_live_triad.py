#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Two strict Integer products plus bias, live installed-path triad.

The production region starts with two strict ``IS``
boxes over signed ``Int`` locals feeding pinned ``integerMul``
calls, summed by ``integerAdd`` and a tail ``integerAdd``, linked
to ``BigNatOps.evalTwoProductsOrNull`` (see Note [Two-product
Integer region without intermediate boxes] in JvmProductionLower
and ``JvmProductionTwoProductsCheck`` for the MSTG shape).

Regression: before ``5b3831831`` these clients emitted the two
``IS`` constructions plus four ordinary binary trials and never
``evalTwoProductsOrNull``, so every linkage assertion fails there.
Positive (+): the canonical ``fromIntegral a * b1 + fromIntegral
(b + 1) * b2 + bias`` shape (the ``+#`` between products mirrors
the real Suite ``bignum-arith-show`` ``limb`` worker in its lifted
dump) and the direct second box, over small/signed values,
cancellation, one-limb wide bias, and the hint-declining wide /
lazy-thunk operands that must fall back exact; plus the unmodified
Suite source compiled ``-O1`` with the harness, linkage-asserted
and run differentially against native pinned GHC.  Every row runs
``-Xverify:all`` on Temurin and GraalVM and byte-compares against
native GHC. The arithmetic cases also use a Python ``int`` oracle.

Negative (-): a ``- bias`` tail (different final shape) links no
region entry yet stays exact; a same-length spoof of the entry
name in ``Main.class`` is refused by both JVMs (nonzero, empty
stdout); malformed numeric argv fails closed with empty stdout.
"""
import os
import subprocess
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
NAME = b"evalTwoProductsOrNull"
SPOOF = b"evalTwoProductsOrNulX"
LINK = ("Method ghcjvm/rts/BigNatOps.evalTwoProductsOrNull:"
        "(Lghcjvm/rts/Fiber;JLjava/lang/Object;JLjava/lang/Object;"
        "Ljava/lang/Object;Lghcjvm/rts/Info;Lghcjvm/rts/Info;"
        "Lghcjvm/rts/Info;)Lghcjvm/rts/Con;")
MIN_INT, MAX_INT = -(2**63), 2**63 - 1
WIDE = 10**40

MAIN_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import System.Environment (getArgs)
{-# NOINLINE fusePlus #-}
fusePlus :: Int -> Integer -> Int -> Integer -> Integer -> Integer
fusePlus a b1 b b2 bias =
  fromIntegral a * b1 + fromIntegral (b + 1) * b2 + bias
{-# NOINLINE fuseDirect #-}
fuseDirect :: Int -> Integer -> Int -> Integer -> Integer -> Integer
fuseDirect a b1 b b2 bias =
  fromIntegral a * b1 + fromIntegral b * b2 + bias
main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : as : b1s : bs : b2s : biass : _) -> do
      let a = read as :: Int
          b1 = read b1s :: Integer
          b = read bs :: Int
          b2 = read b2s :: Integer
          bias = read biass :: Integer
      case mode of
        "plus" -> let !b1v = b1; !b2v = b2; !biasv = bias
                  in print (fusePlus a b1v b b2v biasv)
        "pluslazy" -> print (fusePlus a b1 b b2 bias)
        "direct" -> let !b1v = b1; !b2v = b2; !biasv = bias
                    in print (fuseDirect a b1v b b2v biasv)
        _ -> putStrLn "usage"
    _ -> putStrLn "usage"
"""

SUB_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import System.Environment (getArgs)
{-# NOINLINE fuseSub #-}
fuseSub :: Int -> Integer -> Int -> Integer -> Integer -> Integer
fuseSub a b1 b b2 bias =
  fromIntegral a * b1 + fromIntegral (b + 1) * b2 - bias
main :: IO ()
main = do
  args <- getArgs
  case args of
    (as : b1s : bs : b2s : biass : _) -> do
      let !b1 = read b1s :: Integer
          !b2 = read b2s :: Integer
          !bias = read biass :: Integer
      print (fuseSub (read as) b1 (read bs) b2 bias)
    _ -> putStrLn "usage"
"""


def wrap64(n):
    return ((n + 2**63) % 2**64) - 2**63


def expected(mode, a, b1, b, b2, bias):
    x2 = wrap64(b + 1) if mode.startswith("plus") else b
    return a * b1 + x2 * b2 + bias


# (mode, a, b1, b, b2, bias)
PLUS_CASES = [
    ("plus", 0, 0, 0, 0, 0),
    ("plus", 3, -7, 5, 11, -13),
    ("plus", -3, 7, -5, -11, 13),
    ("plus", 0, 999, 0, -999, 5),
    ("plus", 2, 10, 3, -5, 0),              # products cancel
    ("plus", 2, 10, 3, -5, 2**63),          # cancel + 1-limb IP bias
    ("plus", 5, -4, 9, 2, 0),               # cancel to IS zero bias
    ("plus", MAX_INT, 1, MAX_INT, -1, 7),   # b+1 wraps in Int#
    ("plus", MIN_INT, -1, 0, MIN_INT, -3),
]
DIRECT_CASES = [
    ("direct", 4, -9, -6, 8, 10**50),       # wide multi-limb bias: fallback
    ("direct", -2, WIDE, 3, 7, -WIDE),      # wide b1: fallback
    ("direct", 6, 5, -4, -WIDE, 9),         # wide b2: fallback
    ("direct", MAX_INT, MAX_INT, 1, MAX_INT, MAX_INT),
    ("direct", 1, 2**63, 0, 3, -(2**63)),   # one-limb IP multiplier, minimum IS bias
    ("direct", 2, 10, 4, -5, MIN_INT - 1),  # cancel to one-limb IN bias
    ("direct", MIN_INT, MIN_INT, MIN_INT, MIN_INT, 1),  # exceeds signed 128
]
LAZY_CASES = [
    ("pluslazy", 7, -WIDE, 2, 11, 13),      # suspended b1: peek declines
    ("pluslazy", -5, 12, 4, -13, WIDE),     # suspended bias: peek declines
]
SUB_CASES = [(3, -7, 5, 11, 13), (-2, WIDE, 0, 4, -9), (MAX_INT, 3, 2, -5, 1)]


class TwoProductsLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)
        cls._jars = {}

    def _jar(self, name, src):
        if name in self._jars:
            return self._jars[name]
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--entry", "main", "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        self._jars[name] = (land / "app.jar", land)
        return self._jars[name]

    def _main_lines(self, jar, land, tag="cls"):
        clsdir = land / tag
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(
                z.read("hs/main/Main.class"))
        res = self.run_program([
            str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return [ln.strip() for ln in res.stdout.decode().splitlines()]

    def _assert_linkage(self, jar, land):
        lines = self._main_lines(jar, land)
        self.assertTrue(any(LINK in ln for ln in lines),
                        f"no evalTwoProductsOrNull linkage {LINK!r} in Main")

    def _run_vm(self, java, jar, *args):
        cmd = [str(java), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(jar), *args]
        return self.run_program(cmd)

    def _run_native(self, land, srcs, *args):
        native = land / "native_app"
        if not native.is_file():
            comp = subprocess.run(
                [str(self.native_ghc), "-O1", "-o", str(native), *srcs],
                cwd=land, timeout=300, capture_output=True,
                env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
            self.assertTrue(native.is_file())
        return self.run_program([str(native), *args])

    def _check(self, name, src, rows):
        jar, land = self._jar(name, src)
        for argv, want_int in rows:
            want = (0, f"{want_int}\n".encode(), b"")
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                                 f"{argv}: {java}: {r.stderr[-1000:]!r}")
            r = self._run_native(land, ["Main.hs"], *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                             f"{argv}: native")
        return jar, land

    def test_regression_plus_linkage_small_signed_cancel(self):
        # Failing-first pre-5b3831831: no evalTwoProductsOrNull linkage.
        rows = [(tuple(map(str, c)), expected(*c)) for c in PLUS_CASES]
        jar, land = self._check("main", MAIN_SRC, rows)
        self._assert_linkage(jar, land)

    def test_positive_direct_wide_and_lazy_fallback(self):
        cases = DIRECT_CASES + LAZY_CASES
        rows = [(tuple(map(str, c)), expected(*c)) for c in cases]
        jar, land = self._check("main", MAIN_SRC, rows)
        self._assert_linkage(jar, land)

    def test_positive_suite_reachability_and_differential_run(self):
        land = self.workdir("suite")
        srcs = []
        for rel in ("benchmarks/harness/BenchmarkHarness.hs",
                    "benchmarks/suite/tier2/bignum-arith-show/Main.hs"):
            (land / Path(rel).name).write_bytes((ROOT / rel).read_bytes())
            srcs.append(Path(rel).name)
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--entry", "main", "-o", "app.jar", *srcs]
        self.compile(self.ghc, args, "app.jar", land)
        jar = land / "app.jar"
        self._assert_linkage(jar, land)
        argv = ("--warmup=0", "--iterations=1", "--seed=1",
                "--bits=64", "--rounds=2")
        want = self._run_native(land, srcs, *argv)
        self.assertEqual((want.returncode, want.stderr), (0, b""),
                         f"native suite run: {want.stderr[-1000:]!r}")
        for java in self.vms:
            r = self._run_vm(java, jar, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr),
                             (0, want.stdout, b""), f"suite: {java}")

    def test_negative_sub_tail_shape_declines_exact(self):
        rows = [(tuple(map(str, c)), expected("plus", *c[:-1], -c[-1]))
                for c in SUB_CASES]
        jar, land = self._check("sub", SUB_SRC, rows)
        lines = self._main_lines(jar, land, tag="clssub")
        self.assertFalse(any(LINK in ln for ln in lines),
                         "evalTwoProductsOrNull linked for - bias tail")

    def test_negative_spoofed_endpoint_and_malformed_argv(self):
        jar, land = self._jar("main", MAIN_SRC)
        bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, \
                zipfile.ZipFile(bad, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "hs/main/Main.class":
                    self.assertIn(NAME, data)
                    data = data.replace(NAME, SPOOF)
                zout.writestr(item, data)
        for java in self.vms:
            r = self._run_vm(java, bad, "plus", "3", "-7", "5", "11", "-13")
            self.assertNotEqual(r.returncode, 0,
                                f"{java}: spoofed jar ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"",
                             f"{java}: spoofed jar printed output")
            r = self._run_vm(java, jar, "plus", "x", "1", "1", "1", "1")
            self.assertNotEqual(r.returncode, 0,
                                f"{java}: malformed argv ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"",
                             f"{java}: malformed argv printed output")


if __name__ == "__main__":
    unittest.main()
