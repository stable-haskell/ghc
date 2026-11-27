# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 28 (``pkgcas-dynamic-too`` prebuilt multi-way loader).

``native-hs/pkg-cas/PkgCasUnitLoader.hs`` (production) plus
``native-hs/pkg-cas/PkgCasDynamicTooCheck.hs`` (gate) abolish
``-dynamic-too`` double compilation: a single prebuilt ``.pkg-cas``
unit archive serves the static (``normal``), dynamic (``dyn``), and
profiled (``prof``) way projections from ONE canonical MSTG/interface
payload. The writer emits exactly one ``WAY`` section with three rows
(way codes 1/2/3 with object and RTS flavours) from the same in-memory
unit that produced Section 4 and the header interface hash; the loader
verifies the table and projects one view per way, each carrying the
identical interface hash and resolving symbols through the identical
shared index.

Positive (+): the Haskell gate builds one unit once, opens it once,
and resolves all three way views deterministically with shared
interface identity, canonical flavours, and shared-index lookup, all
while running with ``PATH=""`` and a read-only/unwritable ``TMPDIR``
with zero temp files created and zero external processes spawned
(success under ``PATH=""`` proves no tool dependency; a source scan
proves the loader imports no process/temp-file surface).

Negative (-): an unsupported way tag, a surgically corrupted way
projection table (digests re-signed so only ``WAY`` validation can
fire), and a mismatched ``WAY`` ABI version all fail closed
deterministically (``Left`` with the ``mem-WAY`` section tag) with zero
crashes or hangs (the gate runs under a hard timeout).

Regression: identical inputs build byte-identical ``.pkg-cas`` unit
archives and yield identical way views; two gate processes emit
byte-identical digests.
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
CHECK = PKG_CAS / "PkgCasDynamicTooCheck.hs"
CABAL = PKG_CAS / "pkg-cas.cabal"

# The loader and gate must stay free of process-spawning and temp-file
# surface: no subprocess, shell, tempdir, or file-writing imports.
# Checked structurally (positive leg) and enforced by the sandboxed run.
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


class DynamicTooBuildRecipeTest(unittest.TestCase):
    """The gate compiles with ``-Wall -Werror`` using ``ghc`` on PATH."""

    def test_ghc_present_and_cabal_wires_dynamic_too(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: dynamic-too run deferred")
        text = CABAL.read_text(encoding="utf-8")
        self.assertIn("PkgCasUnitLoader", text)
        self.assertIn("PkgCasDynamicTooCheck", text)

    def test_compiles_wall_werror_without_nix_develop(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: dynamic-too run deferred")
        with tempfile.TemporaryDirectory(prefix="pkgcas-dt-build-") as tmp:
            out = Path(tmp) / "obj"
            exe = Path(tmp) / "dtcheck"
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


class DynamicTooPlusZeroTmpPathTest(unittest.TestCase):
    """One build, one open, three way views with ``PATH=""`` and read-only TMPDIR."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: dynamic-too run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-dt-run-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "dtcheck"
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

    def test_loader_and_gate_have_no_exec_or_temp_surface(self) -> None:
        # The write path (PkgCasWriter atomic install) legitimately uses
        # the filesystem; the zero-/tmp contract binds the loader and the
        # gate, which run under PATH="" with an unwritable TMPDIR.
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

    def test_plus_leg_single_build_three_views_zero_temp(self) -> None:
        ro = self._read_only_tmp()
        before = sorted(p.name for p in ro.iterdir())
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        # One build serves all three ways from the shared payload.
        self.assertIn("dt-plus: ways=normal,dyn,prof", proc.stdout)
        self.assertIn("dt-plus: flavours=1-1,2-2,3-3", proc.stdout)
        self.assertIn("dt-plus: lookup-hit=1 lookup-miss=1", proc.stdout)
        after = sorted(p.name for p in ro.iterdir())
        # Zero temp files created in the designated temp location.
        self.assertEqual(before, after)
        self.assertEqual(after, [])

    def test_way_views_share_one_canonical_iface(self) -> None:
        ro = self._read_only_tmp()
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn("shared=3", proc.stdout)


class DynamicTooMinusFailClosedTest(unittest.TestCase):
    """Out-of-contract way inputs fail closed, never hang."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: dynamic-too run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-dt-minus-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "dtcheck"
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
            "dt-minus: badway=refused corrupt=refused abiver=refused",
            proc.stdout,
        )
        self.assertIn("dt-check: 12 passed, 0 failed", proc.stdout)


class DynamicTooRegressionDeterminismTest(unittest.TestCase):
    """Identical inputs give byte-identical archives and way views."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: dynamic-too run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-dt-reg-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "dtcheck"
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
            "dt-regression: bytes-identical=True views-stable=True", proc.stdout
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
            _marker(first.stdout, "dt-regression: digest="),
            _marker(second.stdout, "dt-regression: digest="),
        )
        self.assertEqual(
            _marker(first.stdout, "dt-plus: ways="),
            _marker(second.stdout, "dt-plus: ways="),
        )
        self.assertEqual(
            _marker(first.stdout, "dt-plus: ways="),
            "dt-plus: ways=normal,dyn,prof",
        )


if __name__ == "__main__":
    unittest.main()
