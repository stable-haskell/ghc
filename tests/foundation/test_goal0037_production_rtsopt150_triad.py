#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (rtsopt150): malformed joined -rtsopts=<mode> diagnostic.

Regression: driver:T11789b (`-c -rtsopts=somw`, pinned source/golden
unchanged) died with the adapter's exit-2 refusal instead of the
pinned frontend's `ghc: unrecognised flag: -rtsopts=somw` banner with
suggestions (exit 1). The malformed token now rides the diagnostic
flags route (adapter -> production argv -> GhcdMain frontend flags ->
pinned parseDynamicFlags), so GHC's own API renders the bytes.
Positive (+): the supported make-lane modes (some, ignoreAll) compile.
Negative (-): valid-but-unsupported `all` and unsafe payloads (empty,
second `=`, digit) keep failing closed with no jar and no GHC banner;
malformed neighbours byte-match the native oracle.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter
import unified_testsuite_argv as uargv
try:
    from .test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, find_jdk_bin
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
ORACLE = Path(os.environ.get("GHC_JVM_NATIVE_ORACLE_GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"))
PINNED = Path(os.environ.get("GHC_JVM_TESTSUITE_SRC",
    "/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src/testsuite"))
TDIR = PINNED / "tests/driver/should_fail"
SRC, GOLDEN = TDIR / "T11789b.hs", TDIR / "T11789b.stderr"
UNSAFE = ("-rtsopts=", "-rtsopts=a=b", "-rtsopts=some1", "-rtsopts=some\nx")


class AdapterRouteTest(unittest.TestCase):
    """Seam-level gates (no artifacts): malformed rides, rest refuse."""
    def test_regression_malformed_rides_c_lane(self):
        for flag in ("-rtsopts=somw", "-rtsopts=bogusmode"):
            out = adapter.compile_arguments(["-c", "T11789b.hs", flag])
            self.assertIn(flag, out)
        out = adapter.compile_arguments(["--make", "-c", "T11789b.hs", "-rtsopts=some"])
        self.assertIn("-rtsopts=some", out)

    def test_negative_valid_all_and_unsafe_refuse(self):
        for flag in ("-rtsopts=all",) + UNSAFE:
            with self.subTest(flag=flag), self.assertRaises(adapter.AdapterError):
                adapter.compile_arguments(["-c", "T11789b.hs", flag])

    def test_production_argv_mirrors_gates(self):
        with tempfile.TemporaryDirectory() as td:
            boot = Path(td) / "boot.jar"; boot.write_bytes(b"x")
            fwd = ["--make", "-c", "-rtsopts=somw", "T11789b.hs"]
            self.assertIn("-rtsopts=somw", uargv.production_argv(fwd, boot))
            for flag in ("-rtsopts=all",) + UNSAFE:
                with self.subTest(flag=flag), self.assertRaises(ValueError):
                    uargv.production_argv(["--make", "-c", flag, "T11789b.hs"], boot)


class InstalledDifferentialTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR"),
                          (ORACLE, "GHC_JVM_NATIVE_ORACLE_GHC"), (SRC, "pinned T11789b.hs"),
                          (GOLDEN, "pinned T11789b.stderr")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-rtsopt150-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        shutil.copyfile(SRC, cls.cwd / "T11789b.hs")  # unchanged pinned bytes
        shutil.copyfile(BOOT, cls.cwd / "boot.jar")
        cls.golden = GOLDEN.read_bytes()
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_PRODUCTION_BOOT_JAR"}
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)

    def run_exe(self, flag, out):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--make", "-c", "--target=jvm", "--rts-abi=production",
                              "--boot-jar", "boot.jar", flag, "-o", out, "T11789b.hs"],
                             cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        return res, target

    def run_oracle(self, flag):
        sub = self.cwd / "oracle"; sub.mkdir(exist_ok=True)
        shutil.copyfile(SRC, sub / "T11789b.hs")
        return subprocess.run([str(ORACLE), "-c", flag, "T11789b.hs"],
                              cwd=sub, timeout=300, capture_output=True, env=self.env)

    def test_regression_t11789b_byte_identical(self):
        res, target = self.run_exe("-rtsopts=somw", "bad.jar")
        self.assertEqual(res.returncode, 1, res.stderr[:2000])
        self.assertEqual(res.stderr, self.golden)
        self.assertEqual(b"", res.stdout); self.assertFalse(target.exists())
        ora = self.run_oracle("-rtsopts=somw")
        self.assertEqual(ora.returncode, 1); self.assertEqual(ora.stderr, self.golden)

    def test_positive_supported_modes_compile(self):
        for mode in ("some", "ignoreAll"):
            with self.subTest(mode=mode):
                res, target = self.run_exe("-rtsopts=" + mode, "ok.jar")
                self.assertEqual(res.returncode, 0, res.stderr[:2000]); self.assertTrue(target.is_file())

    def test_negative_malformed_neighbours_match_oracle(self):
        for flag in ("-rtsopts=bogusmode", "-rtsopts=ignoreall"):
            with self.subTest(flag=flag):
                res, target = self.run_exe(flag, "bad.jar")
                ora = self.run_oracle(flag)
                self.assertEqual(res.returncode, 1); self.assertEqual(ora.returncode, 1)
                self.assertEqual(res.stderr, ora.stderr); self.assertFalse(target.exists())

    def test_negative_all_and_unsafe_refuse_no_banner(self):
        for flag in ("-rtsopts=all",) + UNSAFE:
            with self.subTest(flag=flag):
                res, target = self.run_exe(flag, "bad.jar")
                self.assertNotEqual(res.returncode, 0, res.stderr[:2000])
                self.assertNotIn(b"unrecognised flag", res.stderr)
                self.assertFalse(target.exists())


if __name__ == "__main__":
    unittest.main()
