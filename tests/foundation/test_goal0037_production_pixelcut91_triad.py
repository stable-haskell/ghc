#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 pixelcut91: pixel.sh jar lanes refuse retired Java driver.

Regression: jar lanes accepted an explicit legacy java-compiler
selection (and could default-fallback to it), then spent preflight /
closure minutes before build_testsuite_closure*.py (exe-ghc only)
refused it. Negative (-): explicit java-compiler flag/env and the
GHC_JVM_USE_EXE_GHC=0 opt-out on temurin-jar/graal-jar fail closed
immediately (before GHC_SRC/disk/git/toolchain checks) with the
exe-ghc remedy. Positive (+): exe-ghc selections and the jar default
reach the stage1-exe check (never a Java fallback), flag-over-env
precedence matches the closure builders, and explicit java-compiler
outside jar lanes keeps its existing semantics (reaches TEST_HC check).
Behavioural only: drives scripts/pixel.sh as a subprocess; writes
stay inside a TemporaryDirectory. Hermetic seams: df shim on PATH
(entry_check_disk_min_gb uses plain df) and a minimal fake pinned
GHC_SRC tree (configure.ac 9.14 + testsuite/driver/runtests.py).
"""
from __future__ import annotations
import os, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PIXEL = ROOT / "scripts" / "pixel.sh"
SCRUB = ("GHC_JVM_BACKEND_DRIVER", "GHC_JVM_USE_EXE_GHC", "GHC_JVM_EXE",
         "GHC_JVM_EXE_GHC", "GHC_JVM_TEST_COMPILER", "TEST_HC", "GHC_SRC",
         "GHC_PKG", "GHC_JVM_TEST_COMPILER_PROFILE",
         "GHC_JVM_TEST_RUNTIME_PROFILE", "JAVA_HOME")


class Pixelcut91Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="pixelcut91-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        # Minimal pinned-9.14 GHC_SRC tree accepted by entry_check_ghc_src.
        src = cls.work / "ghc-src"
        (src / "testsuite" / "driver").mkdir(parents=True)
        (src / "configure.ac").write_text(
            "AC_INIT([ghc], [9.14], [ghc@haskell.org])\n")
        (src / "testsuite" / "driver" / "runtests.py").write_text("")
        cls.fake_src = src
        # df shim: entry_check_disk_min_gb reads field 4 of line 2.
        bindir = cls.work / "bin"
        bindir.mkdir()
        df = bindir / "df"
        df.write_text("#!/bin/sh\nprintf 'Filesystem 1K-blocks Used "
                      "Available Use%% Mounted on\\n'\n"
                      "printf 'overlay 1 0 900000000 0%% /\\n'\n")
        df.chmod(0o755)
        cls.bindir = bindir
        cls.missing_exe = str(cls.work / "missing-ghc")
        cls.missing_hc = str(cls.work / "missing-hc")

    def run_pixel(self, variant, extra=(), env_extra=None, src=None):
        env = {k: v for k, v in os.environ.items() if k not in SCRUB}
        env["PATH"] = f"{self.bindir}:{env.get('PATH', '')}"
        env["GHC_SRC"] = str(src if src is not None else self.fake_src)
        env["GHC_JVM_EXE"] = self.missing_exe
        if env_extra:
            env.update(env_extra)
        argv = ["bash", str(PIXEL), f"{variant}@HEAD", "normal",
                "--allow-dirty", *extra]
        proc = subprocess.run(argv, cwd=str(ROOT), env=env,
                              capture_output=True, text=True, timeout=60)
        return proc.returncode, proc.stdout + proc.stderr

    def test_negative_jar_retired_driver_fails_immediately(self):
        bogus_src = self.work / "no-such-ghc-src"  # would fail ghc-src check
        cases = [
            ("temurin-jar", ["--backend-driver", "java-compiler"], {}),
            ("temurin-jar", ["--backend-driver=java-compiler"], {}),
            ("temurin-jar", ["--backend-driver=legacy-java-compiler"], {}),
            ("graal-jar", [], {"GHC_JVM_BACKEND_DRIVER": "java-compiler"}),
            ("graal-jar", [], {"GHC_JVM_BACKEND_DRIVER": "JAVA-COMPILER"}),
            ("temurin-jar", [], {"GHC_JVM_USE_EXE_GHC": "0"}),
            ("graal-jar", [], {"GHC_JVM_USE_EXE_GHC": "false"}),
            ("temurin-jar", [], {"GHC_JVM_USE_EXE_GHC": "off"}),
        ]
        for variant, extra, env_extra in cases:
            with self.subTest(variant=variant, extra=extra, env=env_extra):
                rc, out = self.run_pixel(variant, extra, env_extra,
                                         src=bogus_src)
                self.assertNotEqual(rc, 0, out)
                low = out.lower()
                self.assertIn("retired", low)
                self.assertIn("java-compiler", low)
                self.assertIn("exe-ghc", low)
                # Early: before runner, disk and GHC_SRC preflight.
                self.assertNotIn("missing runner", low)
                self.assertNotIn("disk preflight", low)
                self.assertNotIn("is not a directory", low)

    def test_positive_jar_exe_ghc_and_default_never_fall_back(self):
        cases = [
            ("temurin-jar", ["--backend-driver", "exe-ghc"], {}),
            ("temurin-jar", ["--backend-driver=exe-ghc"], {}),
            ("graal-jar", [], {"GHC_JVM_BACKEND_DRIVER": "exe-ghc"}),
            ("temurin-jar", [], {"GHC_JVM_USE_EXE_GHC": "1"}),
            ("temurin-jar", [], {}),   # default: exe-ghc, never java
            ("graal-jar", [], {}),
            # Flag wins over env (closure precedence): not retired.
            ("temurin-jar", ["--backend-driver", "exe-ghc"],
             {"GHC_JVM_BACKEND_DRIVER": "java-compiler"}),
        ]
        for variant, extra, env_extra in cases:
            with self.subTest(variant=variant, extra=extra, env=env_extra):
                rc, out = self.run_pixel(variant, extra, env_extra)
                self.assertNotEqual(rc, 0, out)  # missing stage1 exe
                self.assertIn("backend-driver=exe-ghc but stage1 exe:ghc "
                              "is not executable", out)
                self.assertNotIn("retired", out.lower())
                self.assertNotIn("TEST_HC is unset", out)

    def test_positive_outside_jar_lanes_preserve_java_semantics(self):
        cases = [
            ("stock", ["--backend-driver", "java-compiler"], {}),
            ("stock-stable-ghc", ["--backend-driver=java-compiler"], {}),
            ("ghc-ng-ncg", [], {"GHC_JVM_BACKEND_DRIVER": "java-compiler"}),
            ("ghc-ng-llvm", [], {"GHC_JVM_USE_EXE_GHC": "0"}),
            ("stock", [], {"GHC_JVM_USE_EXE_GHC": "0"}),
        ]
        for variant, extra, env_extra in cases:
            with self.subTest(variant=variant, extra=extra, env=env_extra):
                env_extra = {**env_extra, "TEST_HC": self.missing_hc}
                rc, out = self.run_pixel(variant, extra, env_extra)
                self.assertNotEqual(rc, 0, out)
                # Preserved: reaches the TEST_HC check, not refused early.
                self.assertIn("is missing or not executable", out)
                self.assertNotIn("retired", out.lower())

    def test_negative_unknown_driver_still_fails_closed(self):
        for variant in ("temurin-jar", "stock"):
            with self.subTest(variant=variant):
                rc, out = self.run_pixel(
                    variant, ["--backend-driver", "bogus"], {})
                self.assertNotEqual(rc, 0, out)
                self.assertIn("unknown backend-driver", out)


if __name__ == "__main__":
    unittest.main()
