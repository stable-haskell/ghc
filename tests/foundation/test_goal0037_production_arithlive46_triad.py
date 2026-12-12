#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Compile upstream arith001 with the production adapter and compare
sandboxed wrapper stdout to the pinned oracle. GHC_JVM_ARITHLIVE46=1
enables the compiler and execution checks on macOS.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402
import run_upstream_runtests as runner  # noqa: E402
PINNED = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-"
              "raw-src/testsuite/tests/numeric/should_run")
PINNED_HS, PINNED_OUT = PINNED / "arith001.hs", PINNED / "arith001.stdout"
EXPECTED = b"42 % 1\n42, 1\n42.0, 1.0\n5910974510923776, -47\n5910974510923776, -47\n"
# Exact stock default TEST_HC_OPTS (test.mk lines 40-61, arith45 argv).
STOCK = ["-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways",
         "-no-user-package-db", "-rtsopts",
         "-fno-warn-missed-specialisations", "-fshow-warning-groups",
         "-fdiagnostics-color=never", "-fno-diagnostics-show-caret",
         "-fprint-error-index-links=never", "-Werror=compat",
         "-dno-debug-output"]
COMPILE_TIMEOUT, RUN_TIMEOUT = 260, 90  # arith45 `timeout 260` / `timeout 90`
LIVE = os.environ.get("GHC_JVM_ARITHLIVE46") == "1"
TEMURIN = "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
BAD_FLAGS = ["-fexternal-interpreter", "-Wfoo", "-dcore-lint=yes"]
ADAPTER, WRAPPER = (ROOT / "scripts/ghc_testsuite_compiler_adapter.py",
                    ROOT / "scripts/ghc_testsuite_target_wrapper.py")

class StockFlagsAndOracleTest(unittest.TestCase):
    def test_regression_pinned_oracle_exact(self):
        if not PINNED_OUT.is_file() or not PINNED_HS.is_file():
            self.skipTest("pinned arith001 oracle absent")
        self.assertEqual(PINNED_OUT.read_bytes(), EXPECTED)
        src = PINNED_HS.read_text(encoding="utf-8")
        self.assertIn("toRational", src); self.assertIn("decodeFloat", src)

    def test_positive_stock_default_flags_exact(self):
        self.assertEqual(runner.DEFAULT_COMPILER_ALWAYS_FLAGS.split(), STOCK)
        self.assertEqual(adapter.common_flags(
            {"ghc_compiler_always_flags": " ".join(STOCK)}, {}, "normal"),
            ["-O0"] + STOCK)
        argv = STOCK + ["-O0", "-o", "arith001", "arith001.hs"]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv)

    def test_negative_bad_flags_refuse_before_exec(self):
        for bad in BAD_FLAGS:
            with self.assertRaises(adapter.AdapterError, msg=bad):
                adapter.compile_arguments(
                    STOCK + [bad, "-O0", "-o", "arith001", "arith001.hs"])
        self.assertEqual(adapter.parse_way("normal"), "normal")
        with self.assertRaises(adapter.AdapterError):
            adapter.parse_way("optasm")

    def test_negative_wrapper_gates_refuse_without_exec(self):
        with tempfile.TemporaryDirectory(prefix="arith46-") as td:
            text = Path(td) / "arith001"
            text.write_text("not a jar\n", encoding="utf-8")
            with self.assertRaises(wrapper.Refused):
                wrapper.detect_target_kind(str(text))
            for target in (str(text), str(Path(td) / "missing")):
                with self.assertRaises(wrapper.Refused, msg=target):
                    wrapper.check_target(target)
        for env in ({}, {wrapper.PROFILE_ENV: "relative.sb"}):
            with self.assertRaises(wrapper.Refused, msg=repr(env)):
                wrapper.runtime_profile(env)
        self.assertEqual(wrapper.target_heap({}), "-Xmx4g")
        for heap in ("-Xmx1g", "-Xmxfast", "599"):
            with self.assertRaises(wrapper.Refused, msg=heap):
                wrapper.target_heap({wrapper.TARGET_JVM_HEAP_ENV: heap})

@unittest.skipUnless(LIVE, "opt-in only: GHC_JVM_ARITHLIVE46=1 for real run")
class LiveArith001Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.exe = Path(os.environ.get("GHC_JVM_EXE") or os.environ.get(
            "GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
        cls.libdir = Path(os.environ.get(
            "GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
        cls.boot = Path(os.environ["GHC_JVM_PRODUCTION_BOOT_JAR"])
        cls.java_home = Path(os.environ.get("JAVA_HOME") or TEMURIN)
        # Opted in: missing prerequisites fail, never skip or fall back.
        for label, path in (("exe", cls.exe), ("libdir", cls.libdir),
                            ("boot", cls.boot), ("JAVA_HOME", cls.java_home),
                            ("pinned hs", PINNED_HS), ("pinned stdout", PINNED_OUT)):
            if not path.exists():
                raise AssertionError(f"missing {label} at {path}")
        if (cls.exe.name, cls.exe.parent.name) != ("ghc", "stage1"):
            raise AssertionError(f"expected stage1/ghc at {cls.exe}")
        cls._tmp = tempfile.TemporaryDirectory(prefix="g37-arithlive46-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.work = Path(cls._tmp.name).resolve()
        # Sandbox profiles exactly as arith45 (compiler vs runtime lanes).
        (cls.work / "compiler.sb").write_text(
            '(version 1)(allow default)(deny network*)(deny file-write*)'
            f'(allow file-write* (subpath "{cls.work}") (literal "/dev/null"))\n')
        (cls.work / "runtime.sb").write_text(
            '(version 1)(allow default)(deny network*)(deny file-write*)'
            f'(allow file-write* (subpath "{cls.work}") (literal "/dev/null"))'
            '(deny file-read* (subpath "/Users"))\n')
        shutil.copyfile(PINNED_HS, cls.work / "arith001.hs")
        cls.env = dict(os.environ); cls.env.pop("GHCRTS", None)  # env44 lane
        cls.env.update({
            "GHC_JVM_BACKEND_DRIVER": "exe-ghc", "GHC_JVM_USE_EXE_GHC": "1",
            "GHC_JVM_EXE": str(cls.exe), "GHC_JVM_TEST_COMPILER": str(cls.exe),
            "GHC_JVM_GHC_LIBDIR": str(cls.libdir),
            "GHC_JVM_PRODUCTION_BOOT_JAR": str(cls.boot),
            "JAVA_HOME": str(cls.java_home), "GHC_JVM_TEST_VARIANT": "temurin-jar",
            "GHC_JVM_TEST_COMPILER_PROFILE": str(cls.work / "compiler.sb"),
            "GHC_JVM_TEST_RUNTIME_PROFILE": str(cls.work / "runtime.sb"),
            "HOME": str(cls.work), "TMPDIR": str(cls.work)})

    def adapter_run(self, cwd, flags, timeout):
        return subprocess.run(
            [sys.executable, "-B", str(ADAPTER), *flags,
             "-O0", "-o", "arith001", "arith001.hs"],
            cwd=cwd, env=self.env, timeout=timeout, capture_output=True)

    def test_regression_live_production_stdout_exact(self):
        self.assertEqual((self.work / "arith001.hs").read_bytes(),
                         PINNED_HS.read_bytes())
        res = self.adapter_run(self.work, STOCK, COMPILE_TIMEOUT)
        self.assertEqual(res.returncode, 0, (res.stdout + res.stderr)[-2000:])
        artifact = self.work / "arith001"
        self.assertTrue(artifact.is_file() and artifact.stat().st_size > 0)
        out = subprocess.run(
            [sys.executable, "-B", str(WRAPPER), "./arith001"],
            cwd=self.work, env=self.env, timeout=RUN_TIMEOUT, capture_output=True)
        self.assertEqual(out.returncode, 0, (out.stdout + out.stderr)[-2000:])
        self.assertEqual(out.stdout, PINNED_OUT.read_bytes())
        self.assertEqual(out.stdout, EXPECTED)

    def test_negative_live_bad_flags_refuse_no_artifact(self):
        bad_dir = self.work / "bad"; bad_dir.mkdir()
        shutil.copyfile(PINNED_HS, bad_dir / "arith001.hs")
        for bad in BAD_FLAGS:
            res = self.adapter_run(bad_dir, STOCK + [bad], COMPILE_TIMEOUT)
            self.assertNotEqual(res.returncode, 0, bad)
            self.assertFalse((bad_dir / "arith001").exists(), bad)

if __name__ == "__main__":
    unittest.main()
