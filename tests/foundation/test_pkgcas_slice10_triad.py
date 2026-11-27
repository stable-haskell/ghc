# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 10 (``pkgcas-slice10`` multi-target isolation).

``native-hs/mstg/PkgCasSlice10.hs`` (production) plus
``native-hs/mstg/PkgCasSlice10Check.hs`` (gate) prove multi-target ABI
isolation (``jvm-unknown-java25`` vs ``x86_64-linux`` vs
``aarch64-darwin`` vs ``wasm32-wasi`` keyed strictly by
``(compiler_epoch, target_triple, rts_abi)`` with zero cross-target
cache poisoning), deterministic compaction with dead-blob sweep
(orphaned chunks reclaimed, live packages preserved, byte-identical
compacted archives across runs and input permutations), and a seeded
bit-flip/truncation fuzzer (``144`` corrupt ``.pkg-cas`` blobs) proving
the reader refuses every corrupt/tampered blob cleanly with zero hangs
or crashes (``INV-QUAL-003``).

Positive (+): one genuine pack under four target triples yields four
disjoint artifacts (same content key, pairwise-distinct bytes, stable
re-reads); foreign epochs and RTS ABIs observe nothing; a 6-blob
archive with 4 live roots sweeps exactly the live set, drops 2
orphans, ignores unknown roots, and compacts byte-identically across
repeated renders and reversed input order; all while running with
``PATH=""`` and a read-only/unwritable ``TMPDIR`` with zero temp files
and zero external processes.

Negative (-): all ``144`` seeded corrupt variants (magic corruption,
version skew, single-bit flips, whole-byte flips, 8-byte patches, and
seeded truncations) are refused by both the index verifier and the
in-memory unit loader with zero acceptances, zero crashes, and zero
hangs (the gate runs under a hard timeout).

Regression: identical inputs build byte-identical ``.pkg-cas`` packs and
byte-identical compacted archives; two gate processes emit
byte-identical regression digests and isolation markers.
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
LIB = PKG_CAS / "PkgCasSlice10.hs"
CHECK = PKG_CAS / "PkgCasSlice10Check.hs"
CABAL = PKG_CAS / "pkg-cas.cabal"

# The slice-10 library and gate must stay free of process-spawning and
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


class Slice10BuildRecipeTest(unittest.TestCase):
    """The gate compiles with ``-Wall -Werror`` using ``ghc`` on PATH."""

    def test_deliverables_exist(self) -> None:
        for path in (LIB, CHECK):
            self.assertTrue(path.is_file(), "missing slice-10 file: " + str(path))

    def test_note_defined_once_and_referenced(self) -> None:
        lib = LIB.read_text(encoding="utf-8")
        definitions = [
            line for line in lib.splitlines()
            if re.match(r"^-- Note \[PkgCas Slice 10 Multi-Target Isolation and Compaction\]$", line)
        ]
        self.assertEqual(
            len(definitions),
            1,
            "Note must be defined exactly once",
        )
        check = CHECK.read_text(encoding="utf-8")
        self.assertIn(
            "See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction] in PkgCasSlice10",
            check,
            "gate must reference the library Note",
        )

    def test_companion_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([LIB, CHECK])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_compiles_wall_werror_without_nix_develop(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: slice-10 run deferred")
        with tempfile.TemporaryDirectory(prefix="pkgcas-s10-build-") as tmp:
            out = Path(tmp) / "obj"
            exe = Path(tmp) / "s10check"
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


class Slice10PlusIsolationTest(unittest.TestCase):
    """Four targets isolate strictly; compaction is deterministic."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-10 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s10-plus-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s10check"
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

    def test_plus_four_targets_isolated(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        match = re.search(r"s10-plus: targets=4 isolated=ok content=([0-9a-f]+)", proc.stdout)
        self.assertIsNotNone(match, "missing s10-plus isolation marker")
        assert match is not None
        self.assertTrue(HEX64.match(match.group(1)) is not None)

    def test_plus_target_artifacts_are_pairwise_distinct(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        match = re.search(r"s10-plus: jvm=([0-9a-f]+) linux=([0-9a-f]+)", proc.stdout)
        self.assertIsNotNone(match, "missing s10-plus artifact marker")
        assert match is not None
        self.assertNotEqual(match.group(1), match.group(2))

    def test_plus_compaction_sweeps_and_renders_deterministically(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        match = re.search(r"s10-plus: live=4 swept=2 compact=([0-9a-f]+)", proc.stdout)
        self.assertIsNotNone(match, "missing s10-plus compaction marker")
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


class Slice10MinusFuzzTest(unittest.TestCase):
    """Every seeded corrupt blob is refused cleanly, never hangs."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-10 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s10-minus-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s10check"
        proc = _compile_check(out, cls._exe)
        assert proc.returncode == 0, proc.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_minus_fuzz_refuses_deterministically(self) -> None:
        ro = _read_only_tmp(Path(self._tmp.name))
        self.addCleanup(os.chmod, ro, 0o755)
        # A hard timeout proves no hangs; nonzero exit or timeout fails.
        proc = _run_sandboxed(self._exe, ro)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        match = re.search(
            r"s10-minus: fuzz=(\d+) refused=(\d+) crashes=0", proc.stdout
        )
        self.assertIsNotNone(match, "missing s10-minus fuzz marker")
        assert match is not None
        total = int(match.group(1))
        refused = int(match.group(2))
        self.assertGreaterEqual(total, 128)
        self.assertEqual(refused, total)
        self.assertRegex(proc.stdout, r"s10-check: \d+ passed, 0 failed")


class Slice10RegressionDeterminismTest(unittest.TestCase):
    """Identical inputs give byte-identical packs and compactions."""

    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: slice-10 run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-s10-reg-")
        out = Path(cls._tmp.name) / "obj"
        cls._exe = Path(cls._tmp.name) / "s10check"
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
            "s10-regression: bytes-identical=True compact-identical=True", proc.stdout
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
            _marker(first.stdout, "s10-regression: digest="),
            _marker(second.stdout, "s10-regression: digest="),
        )
        self.assertEqual(
            _marker(first.stdout, "s10-plus: targets="),
            _marker(second.stdout, "s10-plus: targets="),
        )
        self.assertEqual(
            _marker(first.stdout, "s10-plus: live="),
            _marker(second.stdout, "s10-plus: live="),
        )


if __name__ == "__main__":
    unittest.main()
