# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: ResidentSourceWorker GHC flag parity & shard preservation.

Regression: ResidentSourceWorker (``SourceDriver.run``) rejected the upstream
``ghc_compiler_always_flags`` token ``-no-user-package-db`` with exit 2
(``unknown option: -no-user-package-db``), breaking every 3-Mac sharded test
once ``GHC_JVM_WORKER_CLASSPATH`` was armed. ``pixel_remote_bootstrap.sh`` also
deleted prior shard ``pixel-out/`` directories during sequential variant syncs.

Positive (+): ``SourceDriver.FRONTEND_BOOL_FLAGS``, ``FRONTEND_VALUE_FLAGS``,
and ``--make`` admit the forwarded adapter flag set (``-no-user-package-db``,
``-no-keep-hi-files``, ``-fhpc``, ``-threaded``, ``-package-env``,
``-this-unit-id``, ``-instantiated-with``, ``-dppr-cols``, ``--make``), and
``ResidentSourceWorker`` passes CLI parsing into pipeline discovery.

Negative (-): unknown dash flags (``--bogus``, ``-bad-flag``) fail closed
with exit 2 and ``unknown option`` instead of silently dropping tokens.
"""

import glob
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SOURCE_DRIVER = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "SourceDriver.java"
BOOTSTRAP_SH = REPO / "scripts" / "pixel_remote_bootstrap.sh"
BUILD_ROOT = Path(os.environ.get("BUILD_ROOT", str(REPO / ".build")))


def _worker_classpath() -> str:
    entries = [str(BUILD_ROOT / "jvm" / p) for p in ("compiler", "rts", "validator")]
    bc = glob.glob("/nix/store/*bcprov*/share/java/*.jar")
    if bc:
        entries.append(bc[0])
    return os.pathsep.join(entries)


def _run_worker(req: dict) -> dict:
    proc = subprocess.run(
        ["java", "-Xmx1g", "-cp", _worker_classpath(),
         "ghcjvm.compiler.driver.ResidentSourceWorker"],
        input=json.dumps(req) + "\n",
        text=True, capture_output=True, timeout=60,
        env={k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"},
    )
    if proc.returncode != 0:
        raise AssertionError(f"worker exited {proc.returncode}: {proc.stderr}")
    return json.loads(proc.stdout.strip().splitlines()[-1])


class ResidentWorkerFlagsRegressionTest(unittest.TestCase):
    def test_regression_always_flags_reach_pipeline(self):
        with tempfile.TemporaryDirectory() as tmp:
            hs = Path(tmp) / "Main.hs"
            hs.write_text("module Main where\nmain = putStrLn \"ok\"\n", encoding="utf-8")
            resp = _run_worker({
                "id": "reg",
                "cwd": tmp,
                "timeout_ms": 30000,
                "argv": [
                    "-O0", "-dcore-lint", "-dstg-lint", "-dcmm-lint",
                    "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts",
                    "-fno-warn-missed-specialisations", "-fshow-warning-groups",
                    "-fdiagnostics-color=never", "-fno-diagnostics-show-caret",
                    "-fprint-error-index-links=never", "-Werror=compat",
                    "-dno-debug-output", "-o", str(Path(tmp) / "Main.jar"), str(hs),
                ],
            })
            self.assertNotIn("unknown option", resp["stderr"])
            self.assertIn("GHC_JVM_HOME is not set", resp["stderr"])
            self.assertEqual(resp["rc"], 1)


class ResidentWorkerFlagsPositiveTest(unittest.TestCase):
    def test_positive_value_flags_and_make_reach_pipeline(self):
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "sub").mkdir()
            hs = Path(tmp) / "Mod.hs"
            hs.write_text("module Mod where\nx = 1 :: Int\n", encoding="utf-8")
            resp = _run_worker({
                "id": "pos",
                "cwd": tmp,
                "timeout_ms": 30000,
                "argv": [
                    "--make", "-O0", "-no-user-package-db", "-no-keep-hi-files",
                    "-fhpc", "-threaded", "-package-env", "-", "-this-unit-id", "u1",
                    "-instantiated-with", "A=B", "-working-dir", "sub",
                    "-dppr-cols", "120", str(hs),
                ],
            })
            self.assertNotIn("unknown option", resp["stderr"])
            self.assertIn("GHC_JVM_HOME is not set", resp["stderr"])

    def test_positive_bootstrap_preserves_pixel_out_and_source_lists_flags(self):
        src = SOURCE_DRIVER.read_text(encoding="utf-8")
        for flag in ("\"-no-user-package-db\"", "\"-package-env\"", "\"-this-unit-id\"",
                     "\"-instantiated-with\"", "\"--make\""):
            self.assertIn(flag, src)
        boot = BOOTSTRAP_SH.read_text(encoding="utf-8")
        self.assertIn("git clean -fdx -e .build -e .cache -e pixel-out", boot)
        self.assertIn("rts-build-fast validator-build-fast compiler-build-fast", boot)
        self.assertLess(boot.index("rts-build-fast validator-build-fast compiler-build-fast"),
                        boot.index("run_stage_make prepare-demo-stage"))


class ResidentWorkerFlagsNegativeTest(unittest.TestCase):
    def test_negative_unknown_flag_refused_fail_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            hs = Path(tmp) / "Bad.hs"
            hs.write_text("module Bad where\n", encoding="utf-8")
            for bad in ("--bogus", "-bad-flag"):
                with self.subTest(bad=bad):
                    resp = _run_worker({
                        "id": "neg", "cwd": tmp, "timeout_ms": 30000,
                        "argv": ["-O0", "-no-user-package-db", bad, str(hs)],
                    })
                    self.assertEqual(resp["rc"], 2)
                    self.assertIn(f"unknown option: {bad}", resp["stderr"])


if __name__ == "__main__":
    unittest.main()
