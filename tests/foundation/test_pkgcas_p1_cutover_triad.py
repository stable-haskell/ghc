# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 11 Slice 6 (zero-``/tmp`` ``PATH=""`` cutover).

``native-hs/pkg-cas/PkgCasUnitLoader.hs`` (production) plus
``native-hs/pkg-cas/PkgCasP1CutoverCheck.hs`` (gate) cut the ``.pkg-cas``
driver over to a zero-``/tmp`` in-memory pipeline: prebuilt ``.pkg-cas``
unit archives load directly from read-only memory views with zero
temporary files and zero external tool invocations, and multi-unit
closures (``base``, ``ghc-prim``, ``bytestring``, user units) resolve
from the unit indexes with SHA-256 content verification and
deterministic ABI/version tag checking.

Positive (+): the Haskell gate builds four prebuilt unit archives
purely in memory, opens them via ``openUnitPack``, resolves the closure
dependencies-first (``base``, ``bytestring``, ``ghc-prim``,
``user-app``), and hits one pinned symbol per provider unit, all while
running with ``PATH=""`` and a read-only/unwritable ``TMPDIR`` with
zero temp files created and zero external processes spawned (success
under ``PATH=""`` proves no tool dependency; a source scan proves the
loader imports no process/temp-file surface).

Negative (-): corrupt magic, truncated archives, a SHA-256 payload
bit-flip, a cyclic unit dependency, a missing provider, and an
ABI-skewed unit all fail closed deterministically (``Left``) with zero
crashes or hangs (the gate runs under a hard timeout).

Regression: identical inputs build byte-identical ``.pkg-cas`` unit
archives and yield the identical resolution order, including across
permuted input order; two gate processes emit byte-identical digests.
"""

from __future__ import annotations

import os
import shutil
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PKG_CAS = ROOT / "native-hs" / "pkg-cas"
LOADER = PKG_CAS / "PkgCasUnitLoader.hs"
CHECK = PKG_CAS / "PkgCasP1CutoverCheck.hs"
CABAL = PKG_CAS / "pkg-cas.cabal"

EXPECTED_ORDER = "base-4.18.0,bytestring-0.12.0,ghc-prim-0.11.0,user-app-1.0.0"

# The loader must stay free of process-spawning and temp-file surface:
# no subprocess, shell, tempdir, or file-writing imports. Checked
# structurally (positive leg) and enforced by the sandboxed run.
FORBIDDEN_IMPORTS = (
    "System.Process",
    "System.Cmd",
    "System.IO.Temp",
    "System.Directory",
    "System.Posix.Temp",
)


def _ghc() -> str | None:
    return shutil.which("ghc")


def _compile_check(out_dir: Path, exe: Path) -> subprocess.CompletedProcess[str]:
    """Compile the gate with bare ``ghc`` on PATH (no ``nix develop``).

    Object/interface files are redirected into ``out_dir`` so the
    repository tree stays clean.
    """
    ghc = _ghc()
    assert ghc is not None
    out_dir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [
            ghc, "--make", "-Wall", "-Werror",
            "-inative-hs/pkg-cas",
            str(CHECK),
            "-odir", str(out_dir),
            "-hidir", str(out_dir),
            "-o", str(exe),
        ],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=600,
    )


def _sandbox_env(ro_tmp: Path) -> dict[str, str]:
    """Minimal environment with no PATH and an unwritable TMPDIR."""
    env = {
        "PATH": "",
        "TMPDIR": str(ro_tmp),
        "TMP": str(ro_tmp),
        "TEMP": str(ro_tmp),
    }
    if "HOME" in os.environ:
        env["HOME"] = os.environ["HOME"]
    return env


def _run_sandboxed(exe: Path, ro_tmp: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(exe)],
        env=_sandbox_env(ro_tmp),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
    )


class P1BuildRecipeTest(unittest.TestCase):
    """The gate compiles with ``-Wall -Werror`` using ``ghc`` on PATH."""

    def test_ghc_present_and_cabal_wires_cutover(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: P1 cutover run deferred")
        text = CABAL.read_text(encoding="utf-8")
        self.assertIn("PkgCasUnitLoader", text)
        self.assertIn("PkgCasP1CutoverCheck", text)

    def test_compiles_wall_werror_without_nix_develop(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: P1 cutover run deferred")
        with tempfile.TemporaryDirectory(prefix="pkgcas-p1-build-") as tmp:
            out = Path(tmp) / "obj"
            exe = Path(tmp) / "p1check"
            proc = _compile_check(out, exe)
            self.assertEqual(
                proc.returncode, 0,
                "ghc --make -Wall -Werror failed:\n%s\n%s"
                % (proc.stdout, proc.stderr),
            )
            self.assertTrue(exe.is_file())
            # The build must not leak objects into the source tree.
            leftovers = [
                p for p in PKG_CAS.iterdir()
                if p.suffix in (".o", ".hi")
            ]
            self.assertEqual(leftovers, [])


class P1PlusZeroTmpPathTest(unittest.TestCase):
    """End-to-end lookup + resolution with ``PATH=""`` and read-only TMPDIR."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: P1 cutover run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-p1-run-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "p1check"
        proc = _compile_check(out, cls._exe)
        assert proc.returncode == 0, proc.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _read_only_tmp(self) -> Path:
        ro = Path(self._tmp.name) / "ro-tmp"
        ro.mkdir(exist_ok=True)
        for child in ro.iterdir():
            if child.is_file():
                child.chmod(stat.S_IRUSR | stat.S_IWUSR)
                child.unlink()
        os.chmod(ro, 0o555)
        self.addCleanup(os.chmod, ro, 0o755)
        return ro

    def test_loader_has_no_exec_or_temp_surface(self) -> None:
        for path in (LOADER, CHECK):
            imports = [
                line for line in path.read_text(encoding="utf-8").splitlines()
                if line.lstrip().startswith("import ")
            ]
            for forbidden in FORBIDDEN_IMPORTS:
                self.assertFalse(
                    any(forbidden in line for line in imports),
                    "%s must not import %s (zero-/tmp, PATH=\"\" contract)"
                    % (path.name, forbidden),
                )
            self.assertFalse(any("getTemporaryDirectory" in line for line in imports))
            self.assertFalse(any("writeFile" in line for line in imports))

    def test_plus_leg_zero_tmp_path_safe(self) -> None:
        ro = self._read_only_tmp()
        before = sorted(p.name for p in ro.iterdir())
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn("p1-plus: open=4", proc.stdout)
        self.assertIn("p1-plus: lookup-hit=4 lookup-miss=1", proc.stdout)
        after = sorted(p.name for p in ro.iterdir())
        # Zero temp files created in the designated temp location.
        self.assertEqual(before, after)
        self.assertEqual(after, [])

    def test_expected_resolution_order_pinned(self) -> None:
        ro = self._read_only_tmp()
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn("p1-plus: open=4 resolve-order=" + EXPECTED_ORDER, proc.stdout)


class P1MinusFailClosedTest(unittest.TestCase):
    """Corrupt and out-of-contract inputs fail closed, never hang."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: P1 cutover run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-p1-minus-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "p1check"
        proc = _compile_check(out, cls._exe)
        assert proc.returncode == 0, proc.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_minus_leg_refuses_deterministically(self) -> None:
        ro = Path(self._tmp.name) / "ro-tmp"
        ro.mkdir(exist_ok=True)
        os.chmod(ro, 0o555)
        self.addCleanup(os.chmod, ro, 0o755)
        # A hard timeout proves no hangs; nonzero exit or timeout fails.
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn(
            "p1-minus: magic=refused trunc=refused bitflip=refused "
            "cycle=refused missing=refused abi=refused",
            proc.stdout,
        )
        self.assertIn("p1-cutover-check: 17 passed, 0 failed", proc.stdout)


class P1RegressionDeterminismTest(unittest.TestCase):
    """Identical inputs give byte-identical archives and resolution order."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: P1 cutover run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-p1-reg-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "p1check"
        proc = _compile_check(out, cls._exe)
        assert proc.returncode == 0, proc.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _run(self) -> subprocess.CompletedProcess[str]:
        ro = Path(self._tmp.name) / "ro-tmp"
        ro.mkdir(exist_ok=True)
        os.chmod(ro, 0o555)
        self.addCleanup(os.chmod, ro, 0o755)
        return _run_sandboxed(self._exe, ro)

    def test_regression_leg_stable_within_one_process(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn(
            "p1-regression: bytes-identical=True order-stable=True", proc.stdout
        )

    def test_digests_byte_identical_across_processes(self) -> None:
        first = self._run()
        second = self._run()
        self.assertEqual(first.returncode, 0, first.stderr[-4000:])
        self.assertEqual(second.returncode, 0, second.stderr[-4000:])

        def _marker(out: str, prefix: str) -> str:
            for line in out.splitlines():
                if line.startswith(prefix):
                    return line
            raise AssertionError("missing marker: " + prefix)

        self.assertEqual(
            _marker(first.stdout, "p1-regression: digest="),
            _marker(second.stdout, "p1-regression: digest="),
        )
        self.assertEqual(
            _marker(first.stdout, "p1-plus: open=4 resolve-order="),
            _marker(second.stdout, "p1-plus: open=4 resolve-order="),
        )
        self.assertEqual(
            _marker(first.stdout, "p1-plus: open=4 resolve-order="),
            "p1-plus: open=4 resolve-order=" + EXPECTED_ORDER,
        )


if __name__ == "__main__":
    unittest.main()
