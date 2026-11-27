# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 9 (``pkgcas-slice9`` boot-207 cone fingerprint).

``native-hs/mstg/PkgCasSlice9.hs`` (production) plus
``native-hs/mstg/PkgCasSlice9Check.hs`` (gate) verify the deterministic
boot-dependency-cone transitive digest (``BootConeDigest``) over an
8-module synthetic boot cone modelled on ``GHC.Internal.Base``, prove the
minimal exact transitive rebuild cone for a 1-leaf body edit versus a
1-signature ABI edit against an independent oracle, verify lock-free
multi-reader snapshots concurrently against writer GC sweeps (no torn
reads, no stale symlink resolution), and fail closed on cyclic boot
dependencies, truncated ``.pkg-cas`` index headers, digest mismatch, and
version skew.

Positive (+): the 8-module cone builds deterministically with a stable
root digest; the leaf-body edit rebuilds exactly ``[S9Main.hs]`` with
every other digest unchanged; the ``S9Base`` ABI-signature edit rebuilds
all 8; both cones match the independent oracle; 8 readers verify
snapshots against 400 writer sweeps with zero mismatches; every seqlock
verdict (torn/split/stale/mismatch/ok) is pinned deterministically; all
while running with ``PATH=""`` and a read-only/unwritable ``TMPDIR``
with zero temp files and zero external processes.

Negative (-): a 2-cycle boot dependency, a truncated index image, a
single flipped section byte (auth prefix intact), a foreign ``.pkg-cas``
version (auth re-signed), a stale pinned symlink generation, and an
empty image all fail closed deterministically (attributed ``s9-*``
sections) with zero crashes or hangs (the gate runs under a hard
timeout).

Regression: identical inputs build byte-identical ``.pkg-cas`` packs and
yield identical cone digests; two gate processes emit byte-identical
regression digests and cone markers.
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
LIB = PKG_CAS / "PkgCasSlice9.hs"
CHECK = PKG_CAS / "PkgCasSlice9Check.hs"
CABAL = PKG_CAS / "pkg-cas.cabal"

# The slice-9 library and gate must stay free of process-spawning and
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

HEX16 = re.compile(r"^[0-9a-f]{16}$")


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


def _read_only_tmp(base: Path) -> Path:
    ro = base / "ro-tmp"
    ro.mkdir(exist_ok=True)
    for child in ro.iterdir():
        if child.is_file():
            child.chmod(stat.S_IRUSR | stat.S_IWUSR)
            child.unlink()
    os.chmod(ro, 0o555)
    return ro


class Slice9BuildRecipeTest(unittest.TestCase):
    """The gate compiles with ``-Wall -Werror`` using ``ghc`` on PATH."""

    def test_deliverables_exist(self) -> None:
        for path in (LIB, CHECK):
            self.assertTrue(path.is_file(), "missing slice-9 file: " + str(path))

    def test_note_defined_once_and_referenced(self) -> None:
        lib = LIB.read_text(encoding="utf-8")
        definitions = [
            line for line in lib.splitlines()
            if re.match(r"^-- Note \[PkgCas Slice 9 Boot Cone Fingerprint\]$", line)
        ]
        self.assertEqual(
            len(definitions),
            1,
            "Note must be defined exactly once",
        )
        check = CHECK.read_text(encoding="utf-8")
        self.assertIn(
            "See Note [PkgCas Slice 9 Boot Cone Fingerprint] in PkgCasSlice9",
            check,
            "gate must reference the library Note",
        )

    def test_companion_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([LIB, CHECK])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_compiles_wall_werror_without_nix_develop(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: slice-9 run deferred")
        with tempfile.TemporaryDirectory(prefix="pkgcas-s9-build-") as tmp:
            out = Path(tmp) / "obj"
            exe = Path(tmp) / "s9check"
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


class Slice9PlusConeInvalidationTest(unittest.TestCase):
    """Deterministic cone digest plus minimal exact rebuild cones."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-9 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s9-plus-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s9check"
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

    def test_plus_cone_digest_is_stable_hex(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        match = re.search(r"s9-plus: cone=([0-9a-f]+)", proc.stdout)
        self.assertIsNotNone(match, "missing s9-plus cone marker")
        assert match is not None
        self.assertTrue(HEX16.match(match.group(1)) is not None)

    def test_plus_incremental_cones_are_minimal_exact(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn("s9-plus: leaf-cone=S9Main.hs root=", proc.stdout)
        self.assertIn("s9-plus: abi-cone-size=8 root=", proc.stdout)

    def test_plus_concurrent_readers_verify_without_tears(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        match = re.search(
            r"s9-plus: readers=8 iters=400 sweeps=400 verified=(\d+)"
            r" retries=(\d+) failures=0",
            proc.stdout,
        )
        self.assertIsNotNone(match, "missing concurrency marker")
        assert match is not None
        verified = int(match.group(1))
        retries = int(match.group(2))
        self.assertGreater(verified, 0)
        self.assertEqual(verified + retries, 8 * 400)

    def test_plus_zero_temp_files_created(self) -> None:
        ro = _read_only_tmp(Path(self._tmp.name))
        self.addCleanup(os.chmod, ro, 0o755)
        before = sorted(p.name for p in ro.iterdir())
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        after = sorted(p.name for p in ro.iterdir())
        self.assertEqual(before, after)
        self.assertEqual(after, [])


class Slice9MinusFailClosedTest(unittest.TestCase):
    """Out-of-contract boot/index inputs fail closed, never hang."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-9 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s9-minus-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s9check"
        proc = _compile_check(out, cls._exe)
        assert proc.returncode == 0, proc.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_minus_leg_refuses_deterministically(self) -> None:
        ro = _read_only_tmp(Path(self._tmp.name))
        self.addCleanup(os.chmod, ro, 0o755)
        # A hard timeout proves no hangs; nonzero exit or timeout fails.
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self.assertIn(
            "s9-minus: cycle=refused truncated=refused digest=refused"
            " versionskew=refused symlink=refused",
            proc.stdout,
        )
        self.assertIn(
            "s9-proto: torn=ok stale=ok mismatch=ok stable=ok",
            proc.stdout,
        )
        self.assertRegex(proc.stdout, r"s9-check: \d+ passed, 0 failed")


class Slice9RegressionDeterminismTest(unittest.TestCase):
    """Identical inputs give byte-identical packs and cone digests."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-9 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s9-reg-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s9check"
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
            "s9-regression: bytes-identical=True cone-stable=True", proc.stdout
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
            _marker(first.stdout, "s9-regression: digest="),
            _marker(second.stdout, "s9-regression: digest="),
        )
        self.assertEqual(
            _marker(first.stdout, "s9-plus: cone="),
            _marker(second.stdout, "s9-plus: cone="),
        )


if __name__ == "__main__":
    unittest.main()
