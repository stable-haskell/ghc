#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 Phase C4 (w256-11): zero-Python & zero-Hadrian mechanical gate.

Exercises ``scripts/verify_no_python_or_hadrian_goal0037.py`` against the
Goal 0037 targets (``mk/goal0037-stage12.mk``, ``cabal.project.stage1`` /
``cabal.project.stage2``, ``native-hs/unified-ghc*``) for ``INV-COMP-006``
(zero Python in compiled/wrapped Goal 0037 binaries) and ``INV-COMP-007``
(zero Hadrian invocations or imports).

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live in
this module):

* regression: the exact pre-gate failure -- a Hadrian recipe smuggled
  into the stage makefile and a ``python3`` subprocess call smuggled
  into a unified-ghc source -- went undetected; the gate now refuses
  both with a nonzero exit, a stderr diagnostic, and zero stdout bytes.
* positive (+): clean fixtures pass; the documented allowlist shapes
  (``Hadrian-free`` marker, ``*UsesHadrian = False`` flags, the
  ``hadrian=`` diagnostic label, ``no``/``zero Python`` prose,
  ``test_*.py`` oracle citations) pass; the real ``HEAD`` target
  content, materialized via ``git show`` into a temp root, passes; and
  -- when the stage binaries exist -- live ``--version`` /
  ``--self-check`` probes pass with ``python``/``python3`` shadowed by
  failing shims, plus a ``strings`` static check finds no ``python``.
* negative (-): every synthetic violation class (Hadrian make target,
  ``import Hadrian.*``, Cabal ``build-tool-depends`` on hadrian, bare
  Hadrian prose, ``python`` in a make recipe, a ``"python3"`` spawn
  literal, a non-test ``.py`` reference, an ``env python`` shebang),
  every missing-target shape, and bad CLI usage all fail closed.

This gate needs no Nix, GHC, JDK, or network: fixtures are synthetic
and the real-content leg reads blobs straight from git. No heavy
``make`` builds run here, so no build lock is required.
"""
from __future__ import annotations

import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
VERIFIER = ROOT / "scripts" / "verify_no_python_or_hadrian_goal0037.py"
BUILD_DIR = ROOT / ".build" / "goal0037"
STAGE_BINS = (BUILD_DIR / "stage1" / "unified-ghc", BUILD_DIR / "stage2" / "unified-ghc")

MK_REL = Path("mk/goal0037-stage12.mk")
STAGE1_REL = Path("cabal.project.stage1")
STAGE2_REL = Path("cabal.project.stage2")
HS_REL = Path("native-hs/unified-ghc/src/GHC/Driver/UnifiedCli.hs")
CABAL_REL = Path("native-hs/unified-ghc/unified-ghc.cabal")

CLEAN_MK = """\
# SPDX-License-Identifier: Apache-2.0
# Goal 0037 Phase A: Hadrian-free two-stage build of the unified ghc driver.
all:
\tcabal build --project-file=cabal.project.stage1 exe:unified-ghc
"""

CLEAN_STAGE1 = """\
-- SPDX-License-Identifier: Apache-2.0
-- Goal 0037 Phase A, stage 1: Hadrian-free Cabal build of the unified ghc driver.
packages: native-hs/unified-ghc
"""

CLEAN_STAGE2 = """\
-- SPDX-License-Identifier: Apache-2.0
-- Goal 0037 Phase A, stage 2: Hadrian-free Cabal rebuild of the unified ghc driver.
packages: native-hs/unified-ghc
"""

CLEAN_HS = """\
-- Hadrian-free @ghc@ binary: normal compiler invocations are forwarded
-- in-process (no @ghcd@ subprocess, zero Python).
module GHC.Driver.UnifiedCli (backendUsesHadrian) where
-- Parity legs mirror test_goal0037_w254_fold_ghcd_triad.py.
backendUsesHadrian :: Bool
backendUsesHadrian = False
-- Diagnostic key label: " hadrian=" rendered beside the flag above.
"""

CLEAN_CABAL = """\
-- Goal 0037 Phase A: one Hadrian-free Cabal executable.
-- The library needs only base: no Python, no subprocesses.
name: unified-ghc
"""


def run_verifier(root: Path, *extra: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(VERIFIER), "--root", str(root), *extra],
        capture_output=True,
        timeout=60,
        cwd=str(ROOT),
    )


def write_fixture(root: Path) -> dict[str, Path]:
    paths = {
        "mk": root / MK_REL,
        "stage1": root / STAGE1_REL,
        "stage2": root / STAGE2_REL,
        "hs": root / HS_REL,
        "cabal": root / CABAL_REL,
    }
    contents = {
        "mk": CLEAN_MK,
        "stage1": CLEAN_STAGE1,
        "stage2": CLEAN_STAGE2,
        "hs": CLEAN_HS,
        "cabal": CLEAN_CABAL,
    }
    for key, path in paths.items():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(contents[key], encoding="utf-8")
    return paths


def materialize_head(root: Path) -> int:
    """Copy tracked Goal 0037 target blobs from git HEAD into root."""
    if shutil.which("git") is None:
        raise unittest.SkipTest("no git available to materialize HEAD content")
    tracked = subprocess.run(
        ["git", "ls-files", "--", "mk/goal0037-stage12.mk",
         "cabal.project.stage1", "cabal.project.stage2", "native-hs/unified-ghc"],
        capture_output=True, timeout=60, cwd=str(ROOT), text=True,
    )
    if tracked.returncode != 0:
        raise unittest.SkipTest(f"git ls-files failed: {tracked.stderr.strip()}")
    rels = [line for line in tracked.stdout.splitlines() if line.strip()]
    if not rels:
        raise unittest.SkipTest("no tracked Goal 0037 targets at HEAD")
    for rel in rels:
        shown = subprocess.run(
            ["git", "show", f"HEAD:{rel}"],
            capture_output=True, timeout=60, cwd=str(ROOT),
        )
        if shown.returncode != 0:
            raise AssertionError(f"git show HEAD:{rel} failed: {shown.stderr!r}")
        dest = root / rel
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_bytes(shown.stdout)
    return len(rels)


class FixtureCase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory(prefix="goal0037-c4-")
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.paths = write_fixture(self.root)

    def assert_refused(self, proc: subprocess.CompletedProcess, needle: str) -> None:
        self.assertNotEqual(proc.returncode, 0, "gate unexpectedly passed")
        self.assertEqual(proc.stdout, b"", "refusal leaked stdout bytes")
        self.assertIn(needle, proc.stderr.decode("utf-8", "replace"))

    def assert_passed(self, proc: subprocess.CompletedProcess) -> None:
        self.assertEqual(proc.returncode, 0, proc.stderr.decode("utf-8", "replace"))
        self.assertEqual(proc.stderr, b"")
        self.assertIn(b"goal0037-c4: ok", proc.stdout)


class TestGoal0037C4Regression(FixtureCase):
    """Regression: the exact pre-gate failures this lane was created to catch."""

    def test_regression_hadrian_recipe_in_mk_is_refused(self) -> None:
        with self.paths["mk"].open("a", encoding="utf-8") as handle:
            handle.write("bootstrap:\n\thadrian --build --verbose\n")
        proc = run_verifier(self.root)
        self.assert_refused(proc, "hadrian")

    def test_regression_python3_spawn_in_hs_is_refused(self) -> None:
        with self.paths["hs"].open("a", encoding="utf-8") as handle:
            handle.write('_ = rawSystem "python3" ["setup.py", "build"]\n')
        proc = run_verifier(self.root)
        self.assert_refused(proc, "python")


class TestGoal0037C4Positive(FixtureCase):
    """Positive (+): clean trees and documented allowlist shapes pass."""

    def test_plus_clean_fixture_passes(self) -> None:
        self.assert_passed(run_verifier(self.root))

    def test_plus_real_head_content_passes(self) -> None:
        with tempfile.TemporaryDirectory(prefix="goal0037-c4-head-") as raw:
            head_root = Path(raw)
            count = materialize_head(head_root)
            proc = run_verifier(head_root)
        self.assert_passed(proc)
        self.assertGreaterEqual(count, 5, "expected the full Goal 0037 target set")

    def test_plus_live_probes_ignore_failing_python_shims(self) -> None:
        missing = [str(b) for b in STAGE_BINS if not (b.is_file() and os.access(b, os.X_OK))]
        if missing:
            raise unittest.SkipTest(f"stage binaries not built: {missing}")
        with tempfile.TemporaryDirectory(prefix="goal0037-c4-shims-") as shims:
            for name in ("python", "python3"):
                shim = Path(shims) / name
                shim.write_text("#!/bin/sh\necho 'shadowed python invoked' >&2\nexit 3\n",
                                encoding="utf-8")
                shim.chmod(shim.stat().st_mode | stat.S_IEXEC | stat.S_IXGRP | stat.S_IXOTH)
            env = dict(os.environ)
            env["PATH"] = shims
            for binary in STAGE_BINS:
                for args in (["--version"], ["--self-check"]):
                    proc = subprocess.run(
                        [str(binary), *args], capture_output=True,
                        timeout=60, env=env, cwd=str(ROOT),
                    )
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    self.assertNotEqual(proc.stdout, b"")
                    self.assertNotIn(b"shadowed python invoked", proc.stderr)

    def test_plus_built_binaries_carry_no_python_reference(self) -> None:
        if shutil.which("strings") is None:
            self.skipTest("no strings tool available")
        missing = [str(b) for b in STAGE_BINS if not b.is_file()]
        if missing:
            raise unittest.SkipTest(f"stage binaries not built: {missing}")
        for binary in STAGE_BINS:
            out = subprocess.run(
                ["strings", str(binary)], capture_output=True, timeout=60,
            ).stdout.lower()
            self.assertNotIn(b"python", out, f"{binary} references python")


class TestGoal0037C4Negative(FixtureCase):
    """Negative (-): every synthetic violation class fails closed."""

    def test_minus_hadrian_make_target(self) -> None:
        with self.paths["mk"].open("a", encoding="utf-8") as handle:
            handle.write("hadrian:\n\techo bootstrapping\n")
        self.assert_refused(run_verifier(self.root), "hadrian")

    def test_minus_hadrian_hs_import(self) -> None:
        with self.paths["hs"].open("a", encoding="utf-8") as handle:
            handle.write("import Hadrian.Engine (build)\n")
        self.assert_refused(run_verifier(self.root), "Hadrian")

    def test_minus_hadrian_cabal_build_tool(self) -> None:
        with self.paths["cabal"].open("a", encoding="utf-8") as handle:
            handle.write("  build-tool-depends: hadrian:hadrian\n")
        self.assert_refused(run_verifier(self.root), "hadrian")

    def test_minus_bare_hadrian_prose(self) -> None:
        with self.paths["mk"].open("a", encoding="utf-8") as handle:
            handle.write("# bootstrapped with Hadrian last quarter\n")
        self.assert_refused(run_verifier(self.root), "Hadrian")

    def test_minus_python_in_make_recipe(self) -> None:
        with self.paths["mk"].open("a", encoding="utf-8") as handle:
            handle.write("generate:\n\tpython3 scripts/gen.py\n")
        proc = run_verifier(self.root)
        self.assert_refused(proc, "python")

    def test_minus_python_spawn_literal_in_hs(self) -> None:
        with self.paths["hs"].open("a", encoding="utf-8") as handle:
            handle.write('out <- readProcess "python" ["--version"] ""\n')
        self.assert_refused(run_verifier(self.root), "python")

    def test_minus_non_test_dot_py_reference(self) -> None:
        with self.paths["mk"].open("a", encoding="utf-8") as handle:
            handle.write("# vendored helper at scripts/bootstrap.py\n")
        self.assert_refused(run_verifier(self.root), "bootstrap.py")

    def test_minus_env_python_shebang(self) -> None:
        text = self.paths["hs"].read_text(encoding="utf-8")
        self.paths["hs"].write_text("#!/usr/bin/env python3\n" + text, encoding="utf-8")
        self.assert_refused(run_verifier(self.root), "python")

    def test_minus_missing_stage_makefile_fails_closed(self) -> None:
        self.paths["mk"].unlink()
        self.assert_refused(run_verifier(self.root), "missing required")

    def test_minus_missing_native_tree_fails_closed(self) -> None:
        shutil.rmtree(self.root / "native-hs")
        self.assert_refused(run_verifier(self.root), "missing required")

    def test_minus_missing_root_fails_closed(self) -> None:
        proc = run_verifier(self.root / "does-not-exist")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertNotEqual(proc.stderr, b"")


if __name__ == "__main__":
    unittest.main()
