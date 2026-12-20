#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Scalar IS integer chain without intermediate boxes: live triad.

Regression: in ``let t = IS n in case op1 t y of r1 -> case op2 r1 z
of r2 -> e`` (both operand orders, pinned ADD/SUB/XOR/AND/OR
workers) the production lowering built and charged the IS box, the
op1 result box and the op2 result box, decoding every operand back
through the boxed binary trial.  The chain lowering keeps the word
and each admitted IS operand in long locals, pays both fuel debits
and logical IS charges, boxes the final result once through
``BigNatOps.boxIS``, and reconstructs the exact IS box uncharged
into the untouched body on every decline (gate, unevaluated or
non-IS operand, ADD/SUB overflow).  Pre-fix the emitted Main links
``IntegerFastOps.evalBinaryOrNull`` for the chain and no
``BigNatOps.boxIS`` register pack, so the linkage assertions fail
on the base emitter.  Every leg runs the generated jar under
``-Xverify:all`` on Temurin and GraalVM against independent Python
``int`` oracles and the native GHC oracle on the same argv.

Positive (+): xor/add, swapped xor/add (the canonical tail-sum
``acc + (fromIntegral i xor s)`` orientation), sub/xor, swapped
sub/xor, xor then swapped sub, add/sub, and AND/OR chains plus a
recursive countdown worker, over MIN/MAX/0/small-cache and wide
IP/IN operands; overflow on the *second* op only and a wide
second operand take the exact fallback.  Swapped SUB cases
discriminate operand order: a register leg that swapped its
operands would print the wrong value, while the fallback is
exact.  Negative (-): shape-matching shared (``r2 + box``) and
captured-mid (``later r1 r2``) escapes decline via the lexical
guards, not shape mismatch, with exact outputs and no ``boxIS``
linkage in Main; a nested chain inside a case escape declines the
outer chain (no duplicated lowering) with exact outputs; a
same-length spoof of only the ``boxIS``
endpoint is refused by both JVMs with empty stdout.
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
BOXIS_LINK = ("BigNatOps.boxIS:(Lghcjvm/rts/Fiber;JLghcjvm/rts/Info;)"
              "Lghcjvm/rts/Con;")
BINARY_LINK = "IntegerFastOps.evalBinaryOrNull:"
MIN_INT, MAX_INT, WIDE = -(2**63), 2**63 - 1, 10**60

CHAIN_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Bits ((.&.), (.|.), xor)
import System.Environment (getArgs)
{-# NOINLINE chainBF #-}
chainBF :: Int -> Integer -> Integer -> Integer
chainBF n s acc =
  let !box = fromIntegral n; !r1 = box `xor` s; !r2 = r1 + acc in keepResult r2
{-# NOINLINE chainSF #-}
chainSF :: Int -> Integer -> Integer -> Integer
chainSF n s acc =
  let !box = fromIntegral n; !r1 = s `xor` box; !r2 = r1 + acc in keepResult r2
{-# NOINLINE chainSub #-}
chainSub :: Int -> Integer -> Integer -> Integer
chainSub n s acc =
  let !box = fromIntegral n; !r1 = box - s; !r2 = r1 `xor` acc in keepResult r2
{-# NOINLINE chainS1Sub #-}
chainS1Sub :: Int -> Integer -> Integer -> Integer
chainS1Sub n s acc =
  let !box = fromIntegral n; !r1 = s - box; !r2 = r1 `xor` acc in keepResult r2
{-# NOINLINE chainRSub #-}
chainRSub :: Int -> Integer -> Integer -> Integer
chainRSub n s acc =
  let !box = fromIntegral n; !r1 = box `xor` s; !r2 = acc - r1 in keepResult r2
{-# NOINLINE chainAndOr #-}
chainAndOr :: Int -> Integer -> Integer -> Integer
chainAndOr n s acc =
  let !box = fromIntegral n; !r1 = box .&. s; !r2 = r1 .|. acc in keepResult r2
{-# NOINLINE chainSwappedAndOr #-}
chainSwappedAndOr :: Int -> Integer -> Integer -> Integer
chainSwappedAndOr n s acc =
  let !box = fromIntegral n; !r1 = s .&. box; !r2 = acc .|. r1 in keepResult r2
{-# NOINLINE chainOvf #-}
chainOvf :: Int -> Integer -> Integer -> Integer
chainOvf n s acc =
  let !box = fromIntegral n; !r1 = box + s; !r2 = r1 - acc in keepResult r2
{-# NOINLINE go #-}
go :: Int -> Integer -> Integer -> Integer
go 0 _ acc = acc
go k s acc =
  let !box = fromIntegral k; !r1 = box `xor` s; !r2 = r1 + acc
  in go (k - 1) s r2
-- A direct return makes -O1 turn the second strict case into a tail
-- call. Keep both cases live, including in the refusal probes.
{-# OPAQUE keepResult #-}
keepResult :: Integer -> Integer
keepResult r = r
main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : ns : ss : accs : _) -> do
      let n = read ns :: Int
          s = read ss :: Integer
          acc = read accs :: Integer
      case mode of
        "bflazy" -> print (chainBF n s acc)
        _ -> let !sv = s; !av = acc in case mode of
               "bf" -> print (chainBF n sv av)
               "sf" -> print (chainSF n sv av)
               "sub" -> print (chainSub n sv av)
               "s1s" -> print (chainS1Sub n sv av)
               "rsub" -> print (chainRSub n sv av)
               "andor" -> print (chainAndOr n sv av)
               "aor" -> print (chainSwappedAndOr n sv av)
               "ovf" -> print (chainOvf n sv av)
               "go" -> print (go n sv av)
               _ -> putStrLn "usage-chain"
    _ -> putStrLn "usage-chain"
"""

SHARED_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Bits (xor)
import System.Environment (getArgs)
{-# NOINLINE shareChain #-}
shareChain :: Int -> Integer -> Integer -> Integer
shareChain n s acc =
  let !box = fromIntegral n
      !r1 = box `xor` s
      !r2 = r1 + acc
  in r2 + box
main :: IO ()
main = do
  args <- getArgs
  case args of
    (ns : ss : accs : _) ->
      print (shareChain (read ns) (read ss) (read accs))
    _ -> putStrLn "usage-shared"
"""

CAPTURED_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Bits (xor)
import System.Environment (getArgs)
{-# OPAQUE later #-}
later :: Integer -> Integer -> Integer
later b result = b `seq` result
{-# NOINLINE capChain #-}
capChain :: Int -> Integer -> Integer -> Integer
capChain n s acc =
  let !box = fromIntegral n
      !r1 = box `xor` s
      !r2 = r1 + acc
  in later r1 r2
main :: IO ()
main = do
  args <- getArgs
  case args of
    (ns : ss : accs : _) ->
      print (capChain (read ns) (read ss) (read accs))
    _ -> putStrLn "usage-captured"
"""


NESTED_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Bits (xor)
import System.Environment (getArgs)
{-# NOINLINE nestChain #-}
nestChain :: Int -> Integer -> Integer -> Int -> Integer -> Integer
nestChain n s acc m t =
  let !box = fromIntegral n; !r1 = box `xor` s; !r2 = r1 + acc
  in case r2 + t of
     !r3 ->
       let !box2 = fromIntegral m; !u1 = box2 `xor` r3; !u2 = u1 + acc
       in keepResult u2
-- A direct return makes -O1 turn the second strict case into a tail
-- call. Keep both cases live, including in the refusal probes.
{-# OPAQUE keepResult #-}
keepResult :: Integer -> Integer
keepResult r = r
main :: IO ()
main = do
  args <- getArgs
  case args of
    (ns : ss : accs : ms : ts : _) -> do
      let !n = read ns :: Int; !s = read ss :: Integer
          !acc = read accs :: Integer; !m = read ms :: Int
          !t = read ts :: Integer
      print (nestChain n s acc m t)
    _ -> putStrLn "usage-nested"
"""


def go_expected(k, s, acc):
    while k:
        acc = (k ^ s) + acc
        k -= 1
    return acc


CHAIN_CASES = [
    ("bf", MIN_INT, MAX_INT, -1), ("bf", 0, WIDE, 7),
    ("bf", -3, WIDE, -WIDE), ("bf", 5, 3, 4),
    # Second operand wide only (op1 stays IS): decline to fallback.
    ("bf", 5, 3, WIDE),
    # Second-op ADD overflow only: (5 xor 3) + MAX_INT exceeds MAX.
    ("bf", 5, 3, MAX_INT),
    ("sf", MIN_INT, MAX_INT, 2), ("sf", 7, -WIDE, MAX_INT),
    ("sub", MIN_INT, -1, MAX_INT), ("sub", 9, WIDE, -3),
    # Swapped SUB discriminates operand order at each op.
    ("s1s", 5, 3, 4), ("s1s", MIN_INT, -1, MAX_INT),
    ("rsub", 5, 3, 4), ("rsub", MIN_INT, MAX_INT, -1),
    ("andor", 12, 10, 3), ("andor", MIN_INT, MAX_INT, 7),
    ("andor", -1, WIDE, 0),
    ("aor", 12, 10, 3), ("aor", MIN_INT, MAX_INT, 7),
    ("ovf", MAX_INT, MAX_INT, MIN_INT), ("ovf", MIN_INT, -1, -1),
    # Second-op SUB overflow only: (5 + 3) - MIN_INT exceeds MAX.
    ("ovf", 5, 3, MIN_INT),
    ("bflazy", MIN_INT, WIDE, MAX_INT),
    ("go", 40, 123456789, -5), ("go", 0, WIDE, 9),
]
SHARED_CASES = [(3, WIDE, -7), (MIN_INT, MAX_INT, 2)]
CAPTURED_CASES = [(-11, WIDE, 4), (MAX_INT, -WIDE, 0)]


def chain_expected(mode, n, s, acc):
    if mode in ("bf", "bflazy"):
        return (n ^ s) + acc
    if mode == "sf":
        return (s ^ n) + acc
    if mode == "sub":
        return (n - s) ^ acc
    if mode == "s1s":
        return (s - n) ^ acc
    if mode == "rsub":
        return acc - (n ^ s)
    if mode == "andor":
        return (n & s) | acc
    if mode == "aor":
        return acc | (s & n)
    if mode == "ovf":
        return (n + s) - acc
    return go_expected(n, s, acc)


class ScalarIntegerChainLiveTriad(InstalledCompilerFixture):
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

    def _check(self, name, src, rows):
        jar, land = self._jar(name, src)
        for argv, expected in rows:
            want = (0, f"{expected}\n".encode(), b"")
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                                 f"{name} {argv}: {java}: {r.stderr[-1000:]!r}")
            r = self._run_native(land, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                             f"{name} {argv}: native")
        return jar, land

    def test_regression_chain_linkage(self):
        # Failing-first on base: chain workers link the boxed binary
        # trial for both ops and never the register boxIS pack.
        rows = [((m, str(n), str(s), str(a)), chain_expected(m, n, s, a))
                for m, n, s, a in CHAIN_CASES[:3]]
        jar, land = self._check("chain", CHAIN_SRC, rows)
        lines = self._main_lines(jar, land)
        self.assertGreaterEqual(sum(BOXIS_LINK in ln for ln in lines), 8,
                                "missing register packs in the eight chain workers")
        # The boxed trial must remain linked: it is the mandatory
        # slow path every decline (gate, wide, overflow) falls back to.
        self.assertTrue(any(BINARY_LINK in ln for ln in lines),
                        "no boxed fallback link in Main")

    def test_positive_chain_orders_wide_lazy_overflow(self):
        rows = [((m, str(n), str(s), str(a)), chain_expected(m, n, s, a))
                for m, n, s, a in CHAIN_CASES]
        self._check("chain", CHAIN_SRC, rows)

    def test_negative_shared_and_captured_boxes_decline(self):
        # Shape-matching escapes: shared uses box in the escape
        # (r2 + box); captured passes the mid binder r1 to a nested
        # opaque call (later r1 r2).  Both must decline via the
        # lexical guards, with exact fallback values.
        rows = [((str(n), str(s), str(a)), ((n ^ s) + a) + n)
                for n, s, a in SHARED_CASES]
        jar, land = self._check("shared", SHARED_SRC, rows)
        lines = self._main_lines(jar, land)
        self.assertFalse(any(BOXIS_LINK in ln for ln in lines),
                         "boxIS linked for shared box")
        rows = [((str(n), str(s), str(a)), (n ^ s) + a)
                for n, s, a in CAPTURED_CASES]
        jar, land = self._check("captured", CAPTURED_SRC, rows)
        lines = self._main_lines(jar, land)
        self.assertFalse(any(BOXIS_LINK in ln for ln in lines),
                         "boxIS linked for captured box")

    def test_negative_nested_escape_declines_outer(self):
        # Outer escape is a case holding a second chain: admitting
        # it would lower the inner chain once in the hit leg and
        # again in the decline body (exponential when nested), so
        # the outer chain declines; the value stays exact via the
        # boxed fallback and at most the inner chain links boxIS.
        rows = [((str(n), str(s), str(a), str(m), str(t)),
                 (((n ^ s) + a + t) ^ m) + a)
                for n, s, a, m, t in [(5, 3, 4, 7, 10), (MIN_INT, MAX_INT, -1, 9, 2)]]
        jar, land = self._check("nested", NESTED_SRC, rows)
        lines = self._main_lines(jar, land)
        links = [ln for ln in lines if BOXIS_LINK in ln]
        self.assertLessEqual(len(links), 1, "nested escape chain duplicated")
        self.assertTrue(any(BINARY_LINK in ln for ln in lines),
                        "no boxed fallback link")

    def test_negative_spoofed_endpoint_refused(self):
        jar, land = self._jar("chain", CHAIN_SRC)
        bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, \
                zipfile.ZipFile(bad, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "hs/main/Main.class":
                    # Rename only the boxIS endpoint (same length):
                    # the fallback/show uses of BigNatOps stay valid,
                    # so refusal discriminates the register hit pack.
                    self.assertTrue(b"boxIS" in data, "missing scalar pack endpoint")
                    data = data.replace(b"boxIS", b"boxIQ")
                zout.writestr(item, data)
        for java in self.vms:
            r = self._run_vm(java, bad, "bf", "5", "3", "4")
            self.assertNotEqual(r.returncode, 0,
                                f"{java}: spoofed jar ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"",
                             f"{java}: spoofed jar printed output")


if __name__ == "__main__":
    unittest.main()
