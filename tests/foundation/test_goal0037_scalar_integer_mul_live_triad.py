#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Scalar signed IS-box elimination at pinned integerMul: live triad.

Regression (base e7111b548): a singleton strict
``IS`` box over a signed ``Int`` feeding immediately a saturated
pinned ``integerMul`` (tail call or reference-case scrutinee, either
operand order) was built, charged and decoded by the boxed-box
trial.  The integrated production lowering elides the construction:
the logical IS charge is emitted at the let, and the use site links
``IntegerFastOps.evalMulScalarOrNull(Fiber,long,Object,Info,Info,Info)``
behind the usual fuel/safe-point gate, reconstructing the exact IS
box uncharged on every miss before the untouched general call.
Pre-fix the emitted Main class links ``evalBinaryOrNull`` and never
``evalMulScalarOrNull``, so every positive linkage assertion below
fails on the base emitter.  This file is the installed-compiler
(.hs -> STG -> MSTG -> production) counterpart of the MSTG-level
``JvmScalarMulCheck``: linkage alone is never sufficient here, every
leg also runs the generated jar under ``-Xverify:all`` on Temurin
and GraalVM and checks byte-exact stdout against an independent
Python ``int`` oracle (and the native GHC oracle on the same argv).

Positive (+): ``fromIntegral n * y`` and ``y * fromIntegral n`` as
tail calls, and both orders as reference-case scrutinees, over
argv scalars/strict Integers including ``minBound * maxBound``,
``0``, wide IP (``10**60``) and wide IN (``-(10**60)``) operands.
The tail jar asserts the exact scalar javap descriptor and the
absence of the boxed-box trial in Main; the scrutinee jar asserts
the exact scalar descriptor.  A lazy mode passes a suspended
(thunk) ``y`` so the trial must miss and fall back; output stays
exact.

Negative (-): shapes the gate must decline keep exact outputs on
both JVMs and link no scalar entry in Main -- a single IS box
shared between two mul operations, a box captured by a nested
thunk, and an unsigned ``Word`` scalar.  A spoofed-endpoint leg
rewrites the scalar entry name in the compiled Main class
(same-length byte swap) and requires both JVMs to refuse the jar
(nonzero exit, empty stdout) instead of running it.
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
SCALAR_NAME = b"evalMulScalarOrNull"
SCALAR_LINK = (
    "IntegerFastOps.evalMulScalarOrNull:"
    "(Lghcjvm/rts/Fiber;JLjava/lang/Object;Lghcjvm/rts/Info;"
    "Lghcjvm/rts/Info;Lghcjvm/rts/Info;)Lghcjvm/rts/Con;"
)
BINARY_LINK = "IntegerFastOps.evalBinaryOrNull:"
MIN_INT = -(2**63)
MAX_INT = 2**63 - 1
WIDE = 10**60

TAIL_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import System.Environment (getArgs)
{-# NOINLINE mulBF #-}
mulBF :: Int -> Integer -> Integer
mulBF n y = fromIntegral n * y
{-# NOINLINE mulSF #-}
mulSF :: Int -> Integer -> Integer
mulSF n y = y * fromIntegral n
main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : ns : ys : _) -> do
      let n = read ns :: Int
          y = read ys :: Integer
      case mode of
        "bf" -> let !yv = y in print (mulBF n yv)
        "sf" -> let !yv = y in print (mulSF n yv)
        "bflazy" -> print (mulBF n y)
        "sflazy" -> print (mulSF n y)
        _ -> putStrLn "usage-tail"
    _ -> putStrLn "usage-tail"
"""

SCRUT_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import System.Environment (getArgs)
{-# NOINLINE mulScrutBF #-}
mulScrutBF :: Int -> Integer -> Integer
mulScrutBF n y = case fromIntegral n * y of
  r -> if r == 0 then 0 else r
{-# NOINLINE mulScrutSF #-}
mulScrutSF :: Int -> Integer -> Integer
mulScrutSF n y = case y * fromIntegral n of
  r -> if r == 0 then 0 else r
main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : ns : ys : _) -> do
      let !n = read ns :: Int
          !y = read ys :: Integer
      case mode of
        "sc" -> print (mulScrutBF n y)
        "sc2" -> print (mulScrutSF n y)
        _ -> putStrLn "usage-scrut"
    _ -> putStrLn "usage-scrut"
"""

SHARED_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import System.Environment (getArgs)
{-# NOINLINE shareMul #-}
shareMul :: Int -> Integer -> Integer -> Integer
shareMul n y z =
  let !box = fromIntegral n
  in case box * y of
       r -> r + box * z
main :: IO ()
main = do
  args <- getArgs
  case args of
    (ns : ys : zs : _) ->
      print (shareMul (read ns) (read ys) (read zs))
    _ -> putStrLn "usage-shared"
"""

CAPTURED_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import System.Environment (getArgs)
-- Keep both arguments visible at -O1. A sole use of t in tail
-- position (let t = box * y in t) reduces to a direct multiply.
{-# OPAQUE later #-}
later :: Integer -> Integer -> Integer
later b result = b `seq` result
{-# NOINLINE capMul #-}
capMul :: Int -> Integer -> Integer
capMul n y =
  let !box = fromIntegral n
      t = box * y
  in later box t
main :: IO ()
main = do
  args <- getArgs
  case args of
    (ns : ys : _) -> print (capMul (read ns) (read ys))
    _ -> putStrLn "usage-captured"
"""

UNSIGNED_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Word (Word)
import System.Environment (getArgs)
{-# NOINLINE unsigMul #-}
unsigMul :: Word -> Integer -> Integer
unsigMul w y = fromIntegral w * y
main :: IO ()
main = do
  args <- getArgs
  case args of
    (ws : ys : _) -> do
      let !w = read ws :: Word
          !y = read ys :: Integer
      print (unsigMul w y)
    _ -> putStrLn "usage-unsigned"
"""

# (mode, scalar, other) for the tail jar; expected is scalar*other
# computed by the independent Python oracle in _check_cases.
TAIL_CASES = [
    ("bf", MIN_INT, MAX_INT),
    ("bf", MAX_INT, MIN_INT),
    ("bf", 0, WIDE),
    ("bf", -3, WIDE),
    ("sf", MIN_INT, MAX_INT),
    ("sf", 7, -WIDE),
    ("sf", MAX_INT, MIN_INT),
    ("bflazy", MIN_INT, WIDE),
    ("sflazy", -1, -WIDE),
]
SCRUT_CASES = [
    ("sc", MIN_INT, MAX_INT),
    ("sc", 0, -WIDE),
    ("sc2", MAX_INT, MIN_INT),
    ("sc2", -5, WIDE),
]
SHARED_CASES = [(3, WIDE, -7), (MIN_INT, MAX_INT, 2), (0, -WIDE, 5)]
CAPTURED_CASES = [(-11, WIDE), (MAX_INT, -WIDE), (0, MIN_INT)]
UNSIGNED_CASES = [
    (0, -WIDE),
    (2**63, WIDE),
    (2**64 - 1, MIN_INT),
    (MAX_INT, -3),
]


class ScalarIntegerMulLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)
        cls._jars = {}

    # -- one compile per shape; cases ride argv (no per-case builds) --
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

    def _main_lines(self, jar, land):
        clsdir = land / "cls"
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

    def _run_vm(self, java, jar, *args):
        cmd = [str(java), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(jar), *args]
        return self.run_program(cmd)

    def _run_native(self, land, *args):
        native = land / "native_app"
        if not native.is_file():
            comp = subprocess.run(
                [str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
                cwd=land, timeout=300, capture_output=True,
                env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
            self.assertTrue(native.is_file())
        return self.run_program([str(native), *args])

    def _check(self, name, rows):
        """rows: (argv tuple, independently computed expected int)."""
        jar, land = self._jar(
            name,
            {"tail": TAIL_SRC, "scrut": SCRUT_SRC,
             "shared": SHARED_SRC, "captured": CAPTURED_SRC,
             "unsigned": UNSIGNED_SRC}[name])
        for argv, expected in rows:
            want = (0, f"{expected}\n".encode(), b"")
            got = (argv, want)
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                                 f"{got}: {java}: {r.stderr[-1000:]!r}")
            r = self._run_native(land, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                             f"{got}: native")
        return jar, land

    def _assert_scalar_linkage(self, jar, land, boxed_absent):
        lines = self._main_lines(jar, land)
        self.assertTrue(any(SCALAR_LINK in ln for ln in lines),
                        f"no scalar mul linkage {SCALAR_LINK!r} in Main")
        if boxed_absent:
            self.assertFalse(any(BINARY_LINK in ln for ln in lines),
                             "boxed-box trial still linked in tail Main")

    def test_regression_min_max_tail_both_orders(self):
        # Failing-first on base e7111b548: no evalMulScalarOrNull
        # linkage exists there (boxed trial only), and MIN*MAX
        # overflow-boundary products must still be exact.
        rows = [((m, str(n), str(y)), n * y)
                for m, n, y in TAIL_CASES[:2]
                + [c for c in TAIL_CASES if c[0] == "sf"][:1]]
        jar, land = self._check("tail", rows)
        self._assert_scalar_linkage(jar, land, boxed_absent=True)

    def test_positive_tail_wide_and_lazy_fallback(self):
        rows = [((m, str(n), str(y)), n * y) for m, n, y in TAIL_CASES]
        jar, land = self._check("tail", rows)
        self._assert_scalar_linkage(jar, land, boxed_absent=True)

    def test_positive_scrutinee_both_orders(self):
        rows = [((m, str(n), str(y)), n * y) for m, n, y in SCRUT_CASES]
        jar, land = self._check("scrut", rows)
        self._assert_scalar_linkage(jar, land, boxed_absent=False)

    def test_negative_shared_box_declines(self):
        rows = [((str(n), str(y), str(z)), n * y + n * z)
                for n, y, z in SHARED_CASES]
        jar, land = self._check("shared", rows)
        lines = self._main_lines(jar, land)
        self.assertFalse(any(SCALAR_LINK in ln for ln in lines),
                         "scalar entry linked for shared box")

    def test_negative_captured_box_declines(self):
        rows = [((str(n), str(y)), n * y) for n, y in CAPTURED_CASES]
        jar, land = self._check("captured", rows)
        lines = self._main_lines(jar, land)
        self.assertFalse(any(SCALAR_LINK in ln for ln in lines),
                         "scalar entry linked for thunk-captured box")

    def test_negative_unsigned_scalar_declines(self):
        rows = [((str(w), str(y)), w * y) for w, y in UNSIGNED_CASES]
        jar, land = self._check("unsigned", rows)
        lines = self._main_lines(jar, land)
        self.assertFalse(any(SCALAR_LINK in ln for ln in lines),
                         "scalar entry linked for unsigned Word scalar")

    def test_negative_spoofed_endpoint_refused(self):
        jar, land = self._jar("tail", TAIL_SRC)
        bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, \
                zipfile.ZipFile(bad, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "hs/main/Main.class":
                    self.assertIn(SCALAR_NAME, data)
                    data = data.replace(
                        SCALAR_NAME, b"evalMulScalarOrNulX", 1)
                zout.writestr(item, data)
        for java in self.vms:
            r = self._run_vm(java, bad, "bf", str(MIN_INT), str(MAX_INT))
            self.assertNotEqual(r.returncode, 0,
                                f"{java}: spoofed jar ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"",
                             f"{java}: spoofed jar printed output")

    def test_positive_suite_reachability(self):
        # Verify that a real optimized client actually exercises this path.
        # The original emitter linked only the binary boxed entry here.
        land = self.workdir("suite")
        for rel in ("benchmarks/harness/BenchmarkHarness.hs",
                    "benchmarks/suite/tier2/bignum-arith-show/Main.hs"):
            (land / Path(rel).name).write_bytes((ROOT / rel).read_bytes())
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--entry", "main", "-o", "app.jar",
                "BenchmarkHarness.hs", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        self._assert_scalar_linkage(land / "app.jar", land, boxed_absent=False)


if __name__ == "__main__":
    unittest.main()
