# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 18 (``pkgcas-slice18`` quorum trust chains).

``native-hs/mstg/PkgCasSlice18.hs`` (production) plus
``native-hs/mstg/PkgCasSlice18Check.hs`` (gate) prove multi-signature
quorum release trust chains with epoch key rotation, signed CRL
propagation across offline replicas, and a zero-downgrade rollback
gate: ``verifyQuorum`` checks ``K``-of-``N`` sign-offs over sorted
unique signer IDs (duplicate signer replay never advances toward
quorum), ``rotateCasTrustRoot`` authorizes successor keys only with a
previous-root quorum sign-off plus strict epoch and generation
monotonicity inside a bounded rotation window, and ``verifyArtifact``
rejects artifacts signed by revoked keys even within valid epoch
bounds. Every forgery, replay, downgrade, revocation, or truncation
fails closed.

Positive (+): ``K``-of-``N`` quorums verify at exactly ``K`` and above;
rotation advances epoch and generation across a three-root chain; a
signed CRL revokes a key while other quorums still verify; trust
manifests round-trip bit-identically; all while running with
``PATH=""`` and a read-only/unwritable ``TMPDIR`` with zero temp files
and zero external processes.

Negative (-): duplicate signer replay, unsorted signers, unknown
signers, forged tags, sub-quorum sets, epoch non-monotonicity,
generation downgrades (equal generations included), expired rotation
windows, forged CRL epochs, revoked-signer artifacts and rotations,
validity-window escapes, corrupt manifest shape, and truncated
manifests are all refused with zero acceptances, zero crashes, and
zero hangs (the gate runs under a hard timeout).

Fuzz: a deterministic seeded stream mutates valid manifests and
signature sets (forged CRL epochs, duplicate quorum signatures,
downgraded key generations, expired rotation windows, truncated trust
manifests, bit flips, appends, garbage): 0 crashes, 0 hangs, and every
accepted no-op mutation still verifies to the exact trust bytes.

Regression: rotation chains and manifest digests are byte-identical
within one process and across two gate processes.
"""

from __future__ import annotations

import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PKG_CAS = ROOT / "native-hs" / "mstg"
LIB = PKG_CAS / "PkgCasSlice18.hs"
CHECK = PKG_CAS / "PkgCasSlice18Check.hs"

# The slice-18 library and gate must stay free of process-spawning and
# temp-file surface: no subprocess, shell, tempdir, or file-writing
# imports. Checked structurally (positive leg) and enforced by the
# sandboxed run.
FORBIDDEN_IMPORTS = (
    "System.Process",
    "System.Cmd",
    "System.IO.Temp",
    "System.Directory",
    "System.Posix.Temp",
)

HEX64 = re.compile(r"^[0-9a-f]{64}$")


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        name, ROOT / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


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
            ghc, "--make", "-Wall", "-Werror", "-Wcompat",
            "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
            "-Widentities", "-Wredundant-constraints",
            "-Wmissing-export-lists",
            "-inative-hs/mstg",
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


def _sandbox_env(ro_tmp: dict[str, str]) -> dict[str, str]:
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


def _read_only_tmp(base: Path) -> Path:
    ro = base / "ro-tmp"
    ro.mkdir(exist_ok=True)
    for child in ro.iterdir():
        if child.is_file():
            child.chmod(stat.S_IRUSR | stat.S_IWUSR)
            child.unlink()
    os.chmod(ro, 0o555)
    return ro


class Slice18BuildRecipeTest(unittest.TestCase):
    """The gate compiles with ``-Wall -Werror`` using ``ghc`` on PATH."""

    def test_deliverables_exist(self) -> None:
        for path in (LIB, CHECK):
            self.assertTrue(path.is_file(), "missing slice-18 file: " + str(path))

    def test_note_defined_once_and_referenced(self) -> None:
        lib = LIB.read_text(encoding="utf-8")
        definitions = [
            line for line in lib.splitlines()
            if re.match(r"^-- Note \[PkgCas Slice 18 Quorum Trust Chains\]$", line)
        ]
        self.assertEqual(
            len(definitions),
            1,
            "Note must be defined exactly once",
        )
        check = CHECK.read_text(encoding="utf-8")
        self.assertIn(
            "See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18",
            check,
            "gate must reference the library Note",
        )

    def test_companion_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([LIB, CHECK])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_compiles_wall_werror_without_nix_develop(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: slice-18 run deferred")
        with tempfile.TemporaryDirectory(prefix="pkgcas-s18-build-") as tmp:
            out = Path(tmp) / "obj"
            exe = Path(tmp) / "s18check"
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


class Slice18PlusQuorumRotationTest(unittest.TestCase):
    """Quorum acceptance, rotation chains, and CRL propagation are exact."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-18 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s18-plus-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s18check"
        proc = _compile_check(out, cls._exe)
        assert proc.returncode == 0, proc.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _run(self) -> subprocess.CompletedProcess[str]:
        ro = _read_only_tmp(Path(self._tmp.name))
        self.addCleanup(os.chmod, ro, 0o755)
        return _run_sandboxed(self._exe, ro)

    def test_library_and_gate_have_no_exec_or_temp_surface(self) -> None:
        for path in (LIB, CHECK):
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

    def test_plus_quorum_accepts_at_threshold_and_above(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn("s18-plus: quorum=ok", proc.stdout)

    def test_plus_rotation_chain_advances(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn("s18-plus: rotation=ok", proc.stdout)

    def test_plus_crl_revokes_and_propagates(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn("s18-plus: crl=ok", proc.stdout)
        match = re.search(r"s18-regression: digest=([0-9a-f]+)", proc.stdout)
        self.assertIsNotNone(match, "missing s18 regression digest marker")
        assert match is not None
        self.assertTrue(HEX64.match(match.group(1)) is not None)

    def test_plus_zero_temp_files_created(self) -> None:
        ro = _read_only_tmp(Path(self._tmp.name))
        self.addCleanup(os.chmod, ro, 0o755)
        before = sorted(p.name for p in ro.iterdir())
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        after = sorted(p.name for p in ro.iterdir())
        self.assertEqual(before, after)
        self.assertEqual(after, [])


class Slice18MinusRefusalTest(unittest.TestCase):
    """Every forgery, replay, downgrade, or truncation is refused."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-18 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s18-minus-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s18check"
        proc = _compile_check(out, cls._exe)
        assert proc.returncode == 0, proc.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_minus_refuses_deterministically(self) -> None:
        ro = _read_only_tmp(Path(self._tmp.name))
        self.addCleanup(os.chmod, ro, 0o755)
        # A hard timeout proves no hangs; nonzero exit or timeout fails.
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        match = re.search(
            r"s18-minus: cases=(\d+) refused=(\d+) crashes=0", proc.stdout
        )
        self.assertIsNotNone(match, "missing s18-minus refusal marker")
        assert match is not None
        total = int(match.group(1))
        refused = int(match.group(2))
        self.assertGreaterEqual(total, 28)
        self.assertEqual(refused, total)
        self.assertRegex(proc.stdout, r"s18-check: \d+ passed, 0 failed")


class Slice18FuzzStressTest(unittest.TestCase):
    """Seeded mutation fuzz answers exactly with 0 crashes/hangs."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-18 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s18-fuzz-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s18check"
        proc = _compile_check(out, cls._exe)
        assert proc.returncode == 0, proc.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_fuzz_accounts_every_case(self) -> None:
        ro = _read_only_tmp(Path(self._tmp.name))
        self.addCleanup(os.chmod, ro, 0o755)
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        match = re.search(
            r"s18-fuzz: cases=(\d+) refused=(\d+) accepted=(\d+) crashes=0 hangs=0",
            proc.stdout,
        )
        self.assertIsNotNone(match, "missing s18-fuzz marker")
        assert match is not None
        total = int(match.group(1))
        refused = int(match.group(2))
        accepted = int(match.group(3))
        self.assertGreaterEqual(total, 1000)
        self.assertEqual(refused + accepted, total)


class Slice18RegressionDeterminismTest(unittest.TestCase):
    """Identical sequences digest byte-identically across processes."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-18 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s18-reg-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s18check"
        proc = _compile_check(out, cls._exe)
        assert proc.returncode == 0, proc.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _run(self) -> subprocess.CompletedProcess[str]:
        ro = _read_only_tmp(Path(self._tmp.name))
        self.addCleanup(os.chmod, ro, 0o755)
        return _run_sandboxed(self._exe, ro)

    def test_regression_leg_stable_within_one_process(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn(
            "s18-regression: bytes-identical=True canonical-identical=True",
            proc.stdout,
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
            _marker(first.stdout, "s18-regression: digest="),
            _marker(second.stdout, "s18-regression: digest="),
        )
        self.assertEqual(
            _marker(first.stdout, "s18-plus: quorum="),
            _marker(second.stdout, "s18-plus: quorum="),
        )
        self.assertEqual(
            _marker(first.stdout, "s18-plus: rotation="),
            _marker(second.stdout, "s18-plus: rotation="),
        )


if __name__ == "__main__":
    unittest.main()
