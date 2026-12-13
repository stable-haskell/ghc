#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 prep90 triad: prepare-demo/-stage drop the retired Java compiler.

Behavioural checks go through the public `make` interface only:
dry runs (`make -n`, no recipe executes) plus real fail-closed runs
against a temp BUILD_ROOT that stop at the preflight checks before any
staging write.  The retired Java compiler jar
($(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar, built by compiler-build-fast
from jvm/compiler) must no longer be a prerequisite, a required file,
or a hashed provenance input of prepare-demo / prepare-demo-stage.
Instead the real unified exe (EXE_GHC / GHC_JVM_EXE_GHC, else
$(BUILD_ROOT)/goal0037/stage1/ghc -- the same selection as
scripts/install_unified.sh) is required and SHA-bound in provenance,
while the actual snapshot checks (204 base + 3 extras = 207 pinned
docs, index build + validate, frontend hash) are preserved.

Regression: `make -n prepare-demo` failed with "No rule to make target
'compiler-build-fast'" (and, when that target existed, printed the
compiler-jar requirement and compiler_jar_sha256 provenance).
(+): prepare-demo still resolves frontend + rts-build-fast +
prepare-demo-stage; the stage recipe still carries the 207-doc checks
and binds the real exe (default stage1 path, EXE_GHC override) with
rts/bcprov hashes kept.
(-): real runs fail closed (exit 2, no provenance.txt) when the
frontend is missing, when the compiler exe is missing, and when it is
empty -- never silent success, never a jar alias.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EXE_ENV = ("EXE_GHC", "GHC_JVM_EXE_GHC")


def run_make(args, build_root, extra=(), dry=True):
    env = {k: v for k, v in os.environ.items() if k not in EXE_ENV}
    argv = ["make", "--no-print-directory"]
    if dry:
        argv.append("-n")
    argv += [*args, *extra, f"BUILD_ROOT={build_root}"]
    return subprocess.run(
        argv, cwd=str(ROOT), capture_output=True, text=True, env=env,
        timeout=120)


class Prep90TriadTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="prep90-")
        self.addCleanup(tmp.cleanup)
        self.build = Path(tmp.name) / "build"
        self.build.mkdir()

    def write_exe(self, rel, text="#!/bin/sh\nexit 0\n"):
        p = self.build / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(text, encoding="utf-8")
        p.chmod(0o755)
        return p

    # Regression: no retired compiler-build-fast / compiler jar anywhere.
    def test_regression_prepare_demo_no_java_compiler(self):
        for target in ("prepare-demo", "prepare-demo-stage"):
            with self.subTest(target=target):
                r = run_make([target], self.build)
                out = r.stdout + r.stderr
                self.assertEqual(r.returncode, 0, out)
                self.assertNotIn("compiler-build-fast", out)
                self.assertNotIn("ghc-jvm-compiler.jar", out)
                self.assertNotIn("compiler_jar_sha256", out)

    # Positive (+): real prerequisites and snapshot checks preserved.
    def test_positive_prereqs_and_snapshot_checks_kept(self):
        r = run_make(["prepare-demo"], self.build)
        out = r.stdout + r.stderr
        self.assertEqual(r.returncode, 0, out)
        self.assertIn("ghc-jvm-frontend", out)          # frontend target
        self.assertIn("jvm_module_build_fast.py rts", out)  # rts-build-fast
        self.assertIn("demo_bootlib_index.py build", out)
        self.assertIn("demo_bootlib_index.py validate", out)
        self.assertIn('"204"', out)                      # base-doc count
        self.assertIn('"207"', out)                      # total doc count
        self.assertIn("rts_jar_sha256=", out)
        self.assertIn("bcprov_jar_sha256=", out)

    # Positive (+): real exe bound -- default stage1 path and override.
    def test_positive_real_exe_bound_in_provenance(self):
        default_exe = str(self.build / "goal0037/stage1/ghc")
        r = run_make(["prepare-demo-stage"], self.build)
        out = r.stdout + r.stderr
        self.assertEqual(r.returncode, 0, out)
        self.assertIn("compiler_exe=", out)
        self.assertIn(default_exe, out)
        custom = str(Path(self.build) / "elsewhere/my-ghc")
        r = run_make(["prepare-demo-stage"], self.build,
                     extra=[f"EXE_GHC={custom}"])
        out = r.stdout + r.stderr
        self.assertEqual(r.returncode, 0, out)
        self.assertIn(f"compiler_exe={custom}", out)

    # Negative (-): missing frontend fails closed, nothing staged.
    def test_negative_missing_frontend_refused(self):
        r = run_make(["prepare-demo-stage"], self.build, dry=False)
        self.assertEqual(r.returncode, 2, r.stdout + r.stderr)
        self.assertIn("ghc-jvm-frontend", r.stderr)
        self.assertFalse(
            (self.build / "demo-bootlib/provenance.txt").exists())

    # Negative (-): frontend present but compiler exe missing/empty.
    def test_negative_missing_or_empty_exe_refused(self):
        self.write_exe("frontend/bin/ghc-jvm-frontend")
        r = run_make(["prepare-demo-stage"], self.build, dry=False)
        self.assertEqual(r.returncode, 2, r.stdout + r.stderr)
        self.assertIn("goal0037/stage1/ghc", r.stderr)
        self.assertFalse(
            (self.build / "demo-bootlib/provenance.txt").exists())
        self.write_exe("goal0037/stage1/ghc", text="")
        r = run_make(["prepare-demo-stage"], self.build, dry=False)
        self.assertEqual(r.returncode, 2, r.stdout + r.stderr)
        self.assertIn("goal0037/stage1/ghc", r.stderr)


if __name__ == "__main__":
    unittest.main()
