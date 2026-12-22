#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Scalar IS chain fuel/carrier triad (-O1, installed ghc, both JVMs).

Regression: chain gates used the one-debit gate (fuel>0) while both
hits debit at the end, so fuel==1 underflowed to -1; emitted gates
must require fuel>=2 (ldc2_w 1;lcmp;ifle x2) and the W1 read must
instanceof-decline before its cast (obsOf parity).  Pre-fix both
counts are 0.  The W1 carrier proof is bytecode-level only: no
well-typed Haskell program constructs an R1 carrier bearing IS
info, so no behavioral carrier coverage is claimed here.
Positive (+): xor/add + overflow corners (incl. overflow on the
second op only) exact on both JVMs/native, and exact output under
the supported RTS fuel entry ``ghcjvm.rts.Main --io --fuel 1|2``
(fuel is a timeslice budget reset on yield, so tiny fuel must
still complete).  Negative (-): standalone box`xor`box clash (no
other eligible chain in the module) and quot-first (opcode 6)
chains decline (no boxIS); quot-by-0 fails closed nonzero with
empty stdout; fuel 0 is refused at the Main boundary (usage,
empty stdout) before any guest code runs.  Every worker forces
its intermediates with strict lets so the chain shape is present
in STG, never only as a lazy argument thunk.
"""
import hashlib, json, os, platform, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

BOXIS_LINK = ("BigNatOps.boxIS:(Lghcjvm/rts/Fiber;JLghcjvm/rts/Info;)"
              "Lghcjvm/rts/Con;")
BINARY_LINK = "IntegerFastOps.evalBinaryOrNull:"
MIN_INT, MAX_INT = -(2**63), 2**63 - 1
SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Bits (xor)
import System.Environment (getArgs)
{-# NOINLINE chainBF #-}
chainBF :: Int -> Integer -> Integer -> Integer
chainBF n s acc =
  let !box = fromIntegral n; !r1 = box `xor` s; !r2 = r1 + acc in keepResult r2
{-# NOINLINE chainOvf #-}
chainOvf :: Int -> Integer -> Integer -> Integer
chainOvf n s acc =
  let !box = fromIntegral n; !r1 = box + s; !r2 = r1 - acc in keepResult r2
-- A direct return makes -O1 turn the second strict case into a tail
-- call. Keep both cases live, including in the refusal probes.
{-# OPAQUE keepResult #-}
keepResult :: Integer -> Integer
keepResult r = r
main :: IO ()
main = do
  (mode : ns : ss : accs : _) <- getArgs
  let !n = read ns :: Int; !s = read ss :: Integer; !acc = read accs :: Integer
  case mode of
    "bf" -> print (chainBF n s acc)
    "ovf" -> print (chainOvf n s acc)
    _ -> putStrLn "usage"
"""
# Standalone clash module: the no-boxIS assertion is over the whole
# Main class, so no other eligible chain (e.g. chainOvf) may ride here.
CLASH_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Bits (xor)
import System.Environment (getArgs)
{-# NOINLINE chainBF #-}
chainBF :: Int -> Integer -> Integer -> Integer
chainBF n s acc =
  let !box = fromIntegral n; !r1 = box `xor` box; !r2 = r1 + acc in keepResult r2
-- A direct return makes -O1 turn the second strict case into a tail
-- call. Keep both cases live, including in the refusal probes.
{-# OPAQUE keepResult #-}
keepResult :: Integer -> Integer
keepResult r = r
main :: IO ()
main = do
  (_mode : ns : ss : accs : _) <- getArgs
  let !n = read ns :: Int; !s = read ss :: Integer; !acc = read accs :: Integer
  print (chainBF n s acc)
"""
QUOT_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import System.Environment (getArgs)
{-# NOINLINE quotChain #-}
quotChain :: Int -> Integer -> Integer -> Integer
quotChain n s acc =
  let !box = fromIntegral n; !r1 = box `quot` s; !r2 = r1 + acc in keepResult r2
-- A direct return makes -O1 turn the second strict case into a tail
-- call. Keep both cases live, including in the refusal probes.
{-# OPAQUE keepResult #-}
keepResult :: Integer -> Integer
keepResult r = r
main :: IO ()
main = do
  (ns : ss : accs : _) <- getArgs
  let !n = read ns :: Int; !s = read ss :: Integer; !acc = read accs :: Integer
  print (quotChain n s acc)
"""

GUARDED_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Control.Exception (ArithException (DivideByZero), evaluate, try)
import System.Environment (getArgs)

{-# NOINLINE reduce #-}
reduce :: Integer -> Integer -> Int -> Integer
reduce x divisor rounds = go 0 0
  where
    go !acc r
      | r >= rounds = acc
      | otherwise = go (mod (acc + x) divisor) (r + 1)

main :: IO ()
main = do
  [xs, ds, ns] <- getArgs
  result <- try (evaluate (reduce (read xs) (read ds) (read ns)))
  case result of
    Left DivideByZero -> putStrLn "DivideByZero"
    Left e -> error (show e)
    Right value -> print value
"""


def posi_relative():
    if platform.system() == "Darwin":
        return "native/darwin64/libposixsignal.dylib"
    arch = {"amd64": "x86_64", "arm64": "aarch64"}.get(platform.machine(), platform.machine())
    return f"native/linux-{arch}/libposixsignal.so"

class ScalarIntegerChainFuelCarrierTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal); cls._jars = {}
        # Native-profile posi asset for the ghcjvm.rts.Main --io lane
        # (same resolution as the root183 direct-IO fixture).
        native = cls.libexec / "nativedir"; rel = posi_relative()
        rows = [a for a in json.loads((native / "native.json").read_bytes())["assets"]
                if a.get("role") == "signal" and a.get("path") == rel]
        if len(rows) != 1 or not (native / rel).is_file():
            raise AssertionError(f"published posi asset missing: {rel}")
        cls.posi = native / rel
        if hashlib.sha256(cls.posi.read_bytes()).hexdigest() != rows[0]["sha256"]:
            raise AssertionError("published posi library hash mismatch")
    def _jar(self, name, src):
        if name not in self._jars:
            land = self.workdir(name)
            (land / "Main.hs").write_text(src, encoding="utf-8")
            args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                    "--boot-jar", str(self.libexec / "boot.jar"),
                    "--entry", "main", "-o", "app.jar", "Main.hs"]
            self.compile(self.ghc, args, "app.jar", land)
            self._jars[name] = (land / "app.jar", land)
        return self._jars[name]
    def _main_lines(self, jar, land):
        clsdir = land / "cls"; (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(z.read("hs/main/Main.class"))
        res = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return [ln.strip() for ln in res.stdout.decode().splitlines()]
    def _run_vm(self, java, jar, *args):
        return self.run_program([str(java), "-Xverify:all", "-Xmx256m",
            "--enable-native-access=ALL-UNNAMED", f"-Djava.io.tmpdir={self.cwd}",
            "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-jar", str(jar), *args])
    def _run_fuel(self, java, jar, fuel, *args):
        # Supported RTS fuel entry: ghcjvm.rts.Main consumes --fuel
        # itself (leading -- options) and passes only the trailing
        # program args to the guest.  (Standalone -jar JarMain would
        # forward --fuel to the guest argv instead.)
        cmd = [str(java), "-Xverify:all", "-Xmx256m",
            "--enable-native-access=ALL-UNNAMED", f"-Djava.io.tmpdir={self.cwd}",
            "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-Xrs",
            "-Djava.awt.headless=true", f"-Dghcjvm.posi.lib={self.posi}",
            "-cp", str(self.libexec / "rts-classes"), "ghcjvm.rts.Main",
            # Fat jar already embeds the boot entries; a redundant
            # --boot-jar double-counts them (duplicate boot entry).
            "--profile", "native",
            "--io", "--fuel", str(fuel), str(jar), "Main.main", *args]
        return self.run_program(cmd)
    def _run_native(self, land, *args):
        native = land / "native_app"
        if not native.is_file():
            comp = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native),
                "Main.hs"], cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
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
    def test_regression_fuel2_gates_and_w1_carrier_proof(self):
        # Failing-first on base: gates compare fuel to 0l; the W1
        # cast has no preceding instanceof decline.
        jar, land = self._jar("chain", SRC); lines = self._main_lines(jar, land)
        self.assertTrue(any(BOXIS_LINK in ln for ln in lines), "chain pack absent")
        self.assertTrue(any(BINARY_LINK in ln for ln in lines),
                        "boxed fallback absent")
        # Require both guards in each packed method. Unrelated calls
        # elsewhere in Main must never satisfy the check.
        methods = "\n".join(lines).split("Code:")
        packed = [method for method in methods if BOXIS_LINK in method]
        self.assertGreaterEqual(len(packed), 2, "missing xor/add or add/sub chain")
        for method in packed:
            self.assertIn(BINARY_LINK, method)
            prefix = method.split(BOXIS_LINK, 1)[0].splitlines()
            gates = guarded = 0
            for i, ln in enumerate(prefix):
                window = prefix[i:i + 4]
                if len(window) < 4:
                    continue
                if ("getfield" in ln and "Fiber.fuel:J" in ln
                        and "long 1l" in window[1] and "lcmp" in window[2]
                        and "ifle" in window[3]):
                    gates += 1
                if ("instanceof" in ln and "Con$W1" in ln and "ifeq" in window[1]
                        and "checkcast" in window[3] and "Con$W1" in window[3]):
                    guarded += 1
            self.assertGreaterEqual(gates, 2, f"two fuel>=2 gates, got {gates}")
            self.assertGreaterEqual(guarded, 2, f"two W1 carrier proofs, got {guarded}")

    def test_positive_chain_corners_and_tiny_fuel(self):
        rows = [(("bf", "5", "3", "4"), (5 ^ 3) + 4),
                (("bf", str(MIN_INT), str(MAX_INT), "-1"), (MIN_INT ^ MAX_INT) - 1),
                # Second-op ADD overflow only: (5 xor 3) + MAX_INT.
                (("bf", "5", "3", str(MAX_INT)), (5 ^ 3) + MAX_INT),
                (("ovf", str(MAX_INT), str(MAX_INT), str(MIN_INT)), MAX_INT + MAX_INT - MIN_INT),
                (("ovf", str(MIN_INT), "-1", "-1"), MIN_INT - 1 + 1),
                # Second-op SUB overflow only: (5 + 3) - MIN_INT.
                (("ovf", "5", "3", str(MIN_INT)), (5 + 3) - MIN_INT)]
        self._check("chain", SRC, rows)
        jar, _ = self._jar("chain", SRC)
        for fuel in ("1", "2"):
            for java in self.vms:
                r = self._run_fuel(java, jar, fuel, "bf", "5", "3", "4")
                self.assertEqual((r.returncode, r.stdout, r.stderr), (0, b"10\n", b""),
                                 f"fuel={fuel} {java}: {r.stderr[-1000:]!r}")
        for java in self.vms:
            r = self._run_fuel(java, jar, 0, "bf", "5", "3", "4")
            self.assertEqual(r.returncode, 2, f"fuel=0 {java}: {r.stdout!r}")
            self.assertEqual(r.stdout, b"", f"fuel=0 {java} printed")
            self.assertIn(b"fuel", r.stderr, f"fuel=0 {java}: {r.stderr[-500:]!r}")
    def test_negative_clash_and_opcode_decline(self):
        jar, land = self._check("clash", CLASH_SRC,
                                [(("bf", "5", "3", "4"), 4),
                                 (("bf", str(MIN_INT), str(MAX_INT), "9"), 9)])
        self.assertFalse(any(BOXIS_LINK in ln for ln in self._main_lines(jar, land)),
                         "boxIS pack linked for clashing box operand")
        jar, land = self._check("quot", QUOT_SRC,
                                [(("7", "2", "10"), 13), (("-7", "2", "10"), 7)])
        self.assertFalse(any(BOXIS_LINK in ln for ln in self._main_lines(jar, land)),
                         "boxIS pack linked for quot opcode")
        for java in self.vms:
            r = self._run_vm(java, jar, "7", "0", "10")
            self.assertNotEqual(r.returncode, 0, f"{java}: quot-by-0 ran")
            self.assertEqual(r.stdout, b"", f"{java}: quot-by-0 printed")
        self.assertNotEqual(self._run_native(land, "7", "0", "10").returncode, 0)


    def test_regression_guarded_division_before_split(self):
        # Per-arm binary trials guard fuel > 0. The shared trial must
        # leave fuel for its continuation, so inspect the gate attached
        # to the resolved binary call rather than counting opcodes.
        jar, land = self._jar("guarded", GUARDED_SRC)
        lines = self._main_lines(jar, land)
        calls = []
        gate = None
        for i, line in enumerate(lines):
            if line.startswith("Code:"):
                gate = None
            if "getfield" in line and "Fiber.fuel:J" in line:
                gate = i
            if ("invokestatic" in line
                    and "ghcjvm/rts/IntegerFastOps.evalBinaryOrNull:" in line
                    and gate is not None):
                window = lines[gate:i]
                if (len(window) >= 4 and "long 1l" in window[1]
                        and "lcmp" in window[2] and "ifle" in window[3]
                        and any("JvmDirectSupport.pureRecMustBail" in w for w in window)):
                    calls.append(line)
                gate = None
        self.assertTrue(calls, "no guarded binary trial before the divisor split")

    def test_positive_guarded_continuation_and_fuel(self):
        rows = []
        for x, d in ((-101, 13), (101, -13), (0, -13),
                     (MIN_INT, -1), (2**121 + 7, 2**70 - 1),
                     (-(2**210 + 7), 2**133 - 5)):
            rows.append(((str(x), str(d), "7"), (7 * x) % d))
        jar, _ = self._check("guarded", GUARDED_SRC, rows)
        argv, expected = rows[0]
        for java in self.vms:
            for fuel in (1, 2):
                r = self._run_fuel(java, jar, fuel, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr),
                                 (0, f"{expected}\n".encode(), b""),
                                 f"fuel={fuel} {java}")

    def test_negative_guarded_zero_and_lazy_arguments(self):
        self._check("guarded", GUARDED_SRC, [
            (("7", "0", "1"), "DivideByZero"),
            (("bad", "bad", "0"), 0),
        ])


if __name__ == "__main__":
    unittest.main()
