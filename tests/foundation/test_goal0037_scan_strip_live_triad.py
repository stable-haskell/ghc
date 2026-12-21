#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Verify the installed compiler's unsigned byte-sum loop.

Compile the canonical byte-array source through the production backend.
Check the emitted call and both packed result fields with javap. Compare
the output on both VMs with the pinned native build and the independent
oracle used for the byte-store tests. Neighboring loop shapes must retain
their scalar behavior. Corrupt the method reference to test linkage.
"""
import os
import subprocess
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from tests.foundation.test_goal0037_strip_live_triad import BENCH, ROOT, bench_output

STRIP, SPOOF = b"sumWord8Strip", b"sumWord8StriX"
DESC = "ghcjvm/rts/ByteArray.sumWord8Strip:(Lghcjvm/rts/Fiber;Ljava/lang/Object;JJ)J"
SMALL_ROWS = [("eq", 0, 1, 0, 1), ("eq", 1, 1, 0, 1), ("eq", 251, 2, 0, 1),
              ("copy", 251, 1, 249, 1), ("first-diff", 251, 1, 248, 1),
              ("last-diff", 251, 1, 249, 1)]
CAP_ROWS = [("eq", 4095, 1, 7, 1), ("eq", 4096, 1, 7, 1), ("eq", 4097, 2, 7, 1),
            ("copy", 8193, 1, 7, 1), ("eq", 262144, 1, 3, 1)]


def _byte(i):
    return (i * 37 + 200) % 251


def _signed(i):
    b = _byte(i)
    return b if b < 128 else b - 256


# Each near-miss loop breaks exactly one admission condition of the
# plain strict accumulator scan (see COMMON scaffold below).
NEAR_MISS = {
    "wrong-dependency": ("""
sumLoop :: BA -> Int -> Int
sumLoop ba len = go 0 0
  where
    go !acc i
      | i >= len = acc
      | otherwise = go (acc + fromIntegral (indexBA ba i) + i) (i + 1)
""", lambda n: sum(_byte(i) + i for i in range(n)), (1, 4097)),
    "width-signed-element": ("""
sumLoop :: BA -> Int -> Int
sumLoop ba len = go 0 0
  where
    go !acc i
      | i >= len = acc
      | otherwise = go (acc + indexI8 ba i) (i + 1)
""", lambda n: sum(_signed(i) for i in range(n)), (1, 251)),
    "width-word64-acc": ("""
sumLoop :: BA -> Int -> Word64
sumLoop ba len = go 0 0
  where
    go !acc i
      | i >= len = acc
      | otherwise = go (acc + fromIntegral (indexBA ba i)) (i + 1)
""", lambda n: sum(_byte(i) for i in range(n)), (1, 4097)),
    "non-unit-stride": ("""
sumLoop :: BA -> Int -> Int
sumLoop ba len = go 0 0
  where
    go !acc i
      | i >= len = acc
      | otherwise = go (acc + fromIntegral (indexBA ba i)) (i + 2)
""", lambda n: sum(_byte(i) for i in range(0, n, 2)), (0, 251)),
    "different-exit": ("""
sumLoop :: BA -> Int -> Int
sumLoop ba len = go 0 0
  where
    go !acc i
      | i > len = acc
      | otherwise = go (acc + fromIntegral (indexBA ba i)) (i + 1)
""", lambda n: sum(_byte(i) for i in range(n + 1)), (1, 251)),
    "no-tick-lazy-acc": ("""
sumLoop :: BA -> Int -> Int
sumLoop ba len = go 0 0
  where
    go acc i
      | i >= len = acc
      | otherwise = go (acc + fromIntegral (indexBA ba i)) (i + 1)
""", lambda n: sum(_byte(i) for i in range(n)), (1, 251)),
    "no-tick-unwind": ("""
sumLoop :: BA -> Int -> Int
sumLoop ba len = go 0
  where
    go i
      | i >= len = 0
      | otherwise = fromIntegral (indexBA ba i) + go (i + 1)
""", lambda n: sum(_byte(i) for i in range(n)), (1, 251)),
}

COMMON = """{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.IO (IO (..))
import GHC.Word (Word8 (W8#), Word64)
import System.Environment (getArgs)
data MBA s = MBA (MutableByteArray# s)
data BA = BA ByteArray#
newMBA :: Int -> IO (MBA RealWorld)
newMBA (I# n#) = IO $ \\s -> case newByteArray# n# s of (# s2, arr# #) -> (# s2, MBA arr# #)
writeMBA :: MBA RealWorld -> Int -> Word8 -> IO ()
writeMBA (MBA arr#) (I# i#) (W8# w#) = IO $ \\s -> case writeWord8Array# arr# i# w# s of s2 -> (# s2, () #)
freezeMBA :: MBA RealWorld -> IO BA
freezeMBA (MBA arr#) = IO $ \\s -> case unsafeFreezeByteArray# arr# s of (# s2, ba# #) -> (# s2, BA ba# #)
indexBA :: BA -> Int -> Word8
indexBA (BA ba#) (I# i#) = W8# (indexWord8Array# ba# i#)
indexI8 :: BA -> Int -> Int
indexI8 (BA ba#) (I# i#) = I# (int8ToInt# (indexInt8Array# ba# i#))
fillBytes :: MBA RealWorld -> Int -> IO ()
fillBytes mba len = go 0
  where
    go i
      | i >= len = pure ()
      | otherwise = writeMBA mba i (fromIntegral ((i * 37 + 200) `mod` 251)) >> go (i + 1)
{loop}
main :: IO ()
main = do
  args <- getArgs
  case args of
    (nStr : _) -> do
      let len = read nStr :: Int
      mba <- newMBA (len + 4)
      fillBytes mba (len + 4)
      ba <- freezeMBA mba
      print (sumLoop ba len)
    _ -> putStrLn "usage-scan"
"""


class ScanStripLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms, cls._jars, cls._nat = (temurin, graal), {}, {}
    def _compile_args(self):
        return ["-O1", "--make", "--target=jvm", "--rts-abi=production", "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main", "-o", "app.jar"]
    def _bench(self):
        if "bench" not in self._jars:
            land = self.workdir("bench")
            for rel in BENCH:
                (land / Path(rel).name).write_bytes((ROOT / rel).read_bytes())
            self.compile(self.ghc, self._compile_args() + list(Path(p).name for p in BENCH), "app.jar", land)
            self._jars["bench"] = (land / "app.jar", land, [Path(p).name for p in BENCH])
        return self._jars["bench"]
    def _near(self, tag, loop):
        key = f"near-{tag}"
        if key not in self._jars:
            land = self.workdir(tag)
            (land / "Main.hs").write_text(COMMON.replace("{loop}", loop), encoding="utf-8")
            self.compile(self.ghc, self._compile_args() + ["Main.hs"], "app.jar", land)
            self._jars[key] = (land / "app.jar", land, ["Main.hs"])
        return self._jars[key]
    def _run_vm(self, java, jar, *args):
        return self.run_program([str(java), "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED",
                                 f"-Djava.io.tmpdir={self.cwd}", "-XX:ActiveProcessorCount=2",
                                 "-XX:-UsePerfData", "-jar", str(jar), *args])
    def _run_native(self, key, land, srcs, *args):
        if key not in self._nat:
            native = land / "native_app"
            comp = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), *srcs],
                                  cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:]); self._nat[key] = native
        return self.run_program([str(self._nat[key]), *args])
    def _check(self, jar, land, srcs, key, argv, want):
        for java in self.vms:
            r = self._run_vm(java, jar, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
        r = self._run_native(key, land, srcs, *argv)
        self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")
    def _check_bench(self, rows):
        jar, land, srcs = self._bench()
        for variant, nbytes, rounds, seed_base, iters in rows:
            argv = ("--warmup=0", f"--iterations={iters}", f"--seed={seed_base}",
                    f"--bytes={nbytes}", f"--rounds={rounds}", f"--variant={variant}")
            self._check(jar, land, srcs, "bench", argv, (0, bench_output(variant, nbytes, rounds, seed_base, iters), b""))
    def _scan_sites(self, jar, land):
        """[(name, strip_invokes, method_lines)] from fixture-JDK javap -c -p on Main."""
        clsdir = land / "cls"
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(z.read("hs/main/Main.class"))
        res = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
                                "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
                                "-c", "-p", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        methods, name, sites, lines = [], None, [], []
        for ln in res.stdout.decode().splitlines():
            s = ln.strip()
            if s.endswith(");") and "(" in s and ln.startswith("  ") and not ln.startswith("   "):
                if name is not None:
                    methods.append((name, sites, lines))
                name, sites, lines = s.rsplit("(", 1)[0].rsplit(" ", 1)[-1], [], []
                continue
            if name is not None:
                lines.append(s)
                if f"Method ghcjvm/rts/ByteArray.{STRIP.decode()}:" in s:
                    sites.append(s)
        if name is not None:
            methods.append((name, sites, lines))
        return methods
    def test_regression_rts_signature_and_bench_admission(self):
        res = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
                                "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
                                "-p", "-cp", str(self.libexec / "rts-classes"), "ghcjvm.rts.ByteArray"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertIn(b"public static long sumWord8Strip(ghcjvm.rts.Fiber, java.lang.Object, long, long)",
                      res.stdout, "RTS strip signature missing")
        jar, land, _ = self._bench(); methods = self._scan_sites(jar, land)
        self.assertGreaterEqual(sum(len(m[1]) for m in methods), 1, f"no scan strip invoke: {[m[0] for m in methods]}")
        direct = [m for m in methods if m[1] and m[0].endswith("$direct")]
        self.assertTrue(direct, f"scan strip not in $direct: {[(m[0], len(m[1])) for m in methods]}")
        for name, sites, lines in methods:
            self.assertLessEqual(len(sites), 1, f"{name}: multiple static strip sites")
            for site in sites:
                self.assertIn(DESC, site, f"{name}: wrong strip descriptor")
                after = lines[lines.index(site) + 1: lines.index(site) + 61]
                self.assertTrue(any(" land" in f" {x}" or x.endswith("land") for x in after),
                                f"{name}: no packed-sum commit (land) after strip")
                self.assertTrue(any("lushr" in x for x in after),
                                f"{name}: no packed-count commit (lushr) after strip")
        self._check_bench(SMALL_ROWS)
    def test_positive_cap_boundary_and_long_rows(self):
        self._check_bench(CAP_ROWS)
    def test_negative_spoofed_scan_strip_and_malformed_refused(self):
        jar, land, srcs = self._bench(); bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(bad, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "hs/main/Main.class":
                    self.assertTrue(STRIP in data, "missing sumWord8Strip reference")
                    data = data.replace(STRIP, SPOOF, 1)
                zout.writestr(item, data)
        argv = ("--warmup=0", "--iterations=1", "--seed=0", "--bytes=251", "--rounds=1", "--variant=eq")
        for java in self.vms:
            r = self._run_vm(java, bad, *argv)
            self.assertNotEqual(r.returncode, 0, f"{java}: spoofed jar ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"", f"{java}: spoofed jar printed")
        for bad_argv in [("--warmup=0", "--iterations=1", "--seed=0", "--bytes=abc", "--rounds=1", "--variant=eq"),
                         ("--warmup=0", "--iterations=1", "--seed=abc", "--bytes=251", "--rounds=1", "--variant=eq")]:
            for java in self.vms:
                r = self._run_vm(java, jar, *bad_argv)
                self.assertNotEqual(r.returncode, 0, f"{java}: malformed argv ran"); self.assertEqual(r.stdout, b"")
            r = self._run_native("bench", land, srcs, *bad_argv)
            self.assertNotEqual(r.returncode, 0, "native: malformed argv ran"); self.assertEqual(r.stdout, b"")
    def test_negative_near_miss_shapes_decline_admission(self):
        for tag, (loop, oracle, lens) in NEAR_MISS.items():
            with self.subTest(tag=tag):
                jar, land, srcs = self._near(tag, loop)
                sites = [(m[0], len(m[1])) for m in self._scan_sites(jar, land) if m[1]]
                self.assertEqual(sites, [], f"{tag}: unexpected scan strip invokes: {sites}")
                for n in lens:
                    self._check(jar, land, srcs, f"near-{tag}", (str(n),), (0, f"{oracle(n)}\n".encode(), b""))
        jar, land, srcs = self._near("non-unit-stride", NEAR_MISS["non-unit-stride"][0])
        self._check(jar, land, srcs, "near-non-unit-stride", (), (0, b"usage-scan\n", b""))


if __name__ == "__main__":
    unittest.main()
