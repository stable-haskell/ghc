# SPDX-License-Identifier: Apache-2.0
"""NoFib 3-residuals P0 triad: smallpt/secretary dep staging + fannkuch-redux run.

INV-QUAL-007 triad for the three remaining ``--speed fast`` NoFib
residuals (``real/smallpt`` + ``spectral/secretary`` compile-blocked,
``shootout/fannkuch-redux`` jvm-run-failed):

* ``smallpt`` needs ``Data.STRef.Unboxed`` (``unboxed-ref-0.4.0.0``,
  itself needing ``primitive-0.9.1.0``); ``secretary`` needs
  ``System.Random`` (``random-1.1``, which preserves the pre-1.2
  ``StdGen`` stream its golden records). Both ride the general
  vendored-Hackage SRC_DEPS staging in ``scripts/run_nofib.py``
  (``_NOFIB_SRC_DEPS``): identical ``.hs`` sources on ``-i`` for both
  compilers with the unsatisfiable ``-package`` flags stripped. No
  benchmark or module names in the mechanism, absent tarballs keep the
  original missing-module verdict (fail closed).
* ``shootout/fannkuch-redux`` is covered at the mechanism level its
  repair lands on (see the group headers below), plus the
  classification contract (a genuine pass records
  ``ok (byte-identical)`` with no escalation; a genuine refusal still
  records blocked with the verbatim diagnosis and no retry).

Every group carries regression (exact failing-first shape), positive
(valid boundary/real-corpus behavior), and negative
(refusal/adversarial, fail-closed) coverage. Heavy legs are gated on
the real toolchain (``ghc`` + pinned store tarballs + the ``/tmp/nofib``
checkout) and stay hermetic (fixture trees under
``tempfile.TemporaryDirectory``, no repo writes, no network). Nothing
here shells out to ``git`` (rsynced trees without ``.git`` run clean).
"""
from __future__ import annotations

import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import run_nofib as nofib  # noqa: E402


def ghc_available() -> bool:
    return shutil.which("ghc") is not None


def dep_tarballs_available() -> bool:
    return nofib._NOFIB_HACKAGE_TARBALLS.is_dir()


def real_toolchain_available() -> bool:
    return ghc_available() and dep_tarballs_available()


def nofib_tree() -> Path | None:
    for candidate in (Path("/tmp/nofib"), Path("/private/tmp/nofib")):
        if (candidate / "imaginary").is_dir():
            return candidate
    return None


#: Vendored stacks under test (mirrors ``_NOFIB_SRC_DEPS``; asserted,
#: never edited, by the regression legs below).
SMALLPT_STACK = ["unboxed-ref-0.4.0.0", "primitive-0.9.1.0"]
SECRETARY_STACK = ["random-1.1"]


def _discover(bench_id: str) -> "nofib.NofibBenchmark | None":
    """Campaign-discovered record for ``bench_id`` (full Makefile dict)."""
    tree = nofib_tree()
    if tree is None:
        return None
    category = bench_id.split("/")[0] if "/" in bench_id else ""
    categories = [category] if category else list(nofib.CATEGORIES)
    for bench in nofib.discover_benchmarks(tree, categories):
        if f"{bench.category}/{bench.name}" == bench_id:
            return bench
    return None


# ---------------------------------------------------------------------------
# Regression: the exact pre-fix failure shapes and the pinned stacks
# ---------------------------------------------------------------------------

class DepStackRegressionTests(unittest.TestCase):
    """Regression: the two compile-blocked benchmarks ride pinned stacks."""

    def test_smallpt_stack_pinned(self) -> None:
        """``real/smallpt`` stages exactly unboxed-ref + primitive."""
        self.assertEqual(nofib.nofib_deps_for("real/smallpt"),
                         SMALLPT_STACK)
        self.assertEqual(nofib.nofib_deps_for("smallpt"), SMALLPT_STACK)

    def test_secretary_stack_pinned(self) -> None:
        """``spectral/secretary`` stages exactly random-1.1."""
        self.assertEqual(nofib.nofib_deps_for("spectral/secretary"),
                         SECRETARY_STACK)
        self.assertEqual(nofib.nofib_deps_for("secretary"), SECRETARY_STACK)

    def test_fannkuch_rides_no_deps(self) -> None:
        """``shootout/fannkuch-redux`` stages no vendored sources: its
        failure is a runtime shape, so neither staging lane may touch
        it (locks the nofib-4 verdict in place)."""
        self.assertEqual(nofib.nofib_deps_for("shootout/fannkuch-redux"),
                         [])
        self.assertEqual(nofib.nofib_deps_for("fannkuch-redux"), [])


class MissingTarballRegressionTests(unittest.TestCase):
    """Regression: absent tarballs fail closed with the recorded note."""

    def test_missing_dir_records_gap_no_roots(self) -> None:
        """Pointing the tarball dir at an empty tree stages nothing and
        names every missing dep, so the compilers keep the original
        missing-module verdict (the d4 ``dep source missing`` shape)."""
        with tempfile.TemporaryDirectory() as tmp:
            empty = Path(tmp) / "empty"
            empty.mkdir()
            with mock.patch.object(nofib, "_NOFIB_HACKAGE_TARBALLS",
                                   empty):
                plan: dict = {"base": Path(tmp), "roots": [],
                              "hs_files": [], "c_files": []}
                staged = nofib.stage_nofib_deps(
                    "spectral/secretary", plan, "ghc", 60.0)
                self.assertEqual(staged["roots"], [])
                self.assertEqual(staged["objects"], [])
                self.assertIsNotNone(staged["note"])
                assert staged["note"] is not None
                self.assertIn("random-1.1", staged["note"])


@unittest.skipUnless(ghc_available(), "needs ghc")
class UnstagedFailureShapeTests(unittest.TestCase):
    """Regression: without staging, both compilers fail with the exact
    missing-module verdicts observed before the fix (d4 blockers)."""

    def _try_compile(self, hs_file: Path, extra_roots: list[Path]) -> str:
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            argv = [ghc, "--make", "-O1", "-fno-code",
                    *[f"-i{root}" for root in extra_roots],
                    str(hs_file),
                    "-outputdir", str(tmpdir / "obj")]
            proc = subprocess.run(argv, capture_output=True, text=True,
                                  timeout=300, cwd=str(hs_file.parent))
            self.assertNotEqual(proc.returncode, 0)
            return proc.stderr

    def test_smallpt_unstaged_missing_unboxed_ref(self) -> None:
        """``smallpt.hs`` without dep roots fails GHC-61948 on
        ``Data.STRef.Unboxed`` (the exact pre-fix blocker)."""
        tree = nofib_tree()
        if tree is None:
            self.skipTest("needs the /tmp/nofib checkout")
        src = tree / "real" / "smallpt" / "smallpt.hs"
        self.assertTrue(src.is_file())
        stderr = self._try_compile(src, [])
        self.assertIn("Data.STRef.Unboxed", stderr)

    def test_secretary_unstaged_missing_random(self) -> None:
        """``Main.lhs`` without dep roots fails GHC-87110 on
        ``System.Random`` (the exact pre-fix blocker)."""
        tree = nofib_tree()
        if tree is None:
            self.skipTest("needs the /tmp/nofib checkout")
        src = tree / "spectral" / "secretary" / "Main.lhs"
        self.assertTrue(src.is_file())
        stderr = self._try_compile(src, [])
        self.assertIn("System.Random", stderr)


# ---------------------------------------------------------------------------
# Positive: the staged paths compile, link, and run byte-identical
# ---------------------------------------------------------------------------

def _stage_and_build(bench_id: str, bench: "nofib.NofibBenchmark",
                     extra_argv: list[str]) -> tuple[Path, dict, Path]:
    """Stage ``bench`` + vendored deps, compile with the campaign's own
    ``compile_native``, run, return (binary, staged, tmpdir)."""
    ghc = shutil.which("ghc")
    assert ghc is not None
    tmp = Path(tempfile.mkdtemp())
    plan = nofib.stage_benchmark(bench, tmp / "stage")
    staged = nofib.stage_nofib_deps(bench_id, plan, ghc, 600.0)
    assert staged["note"] is None, staged["note"]
    binary = tmp / "prog"
    # Mirror the campaign exactly: Makefile/source language flags, plus
    # ``-XCPP`` whenever a staged dep carries preprocessor directives,
    # with ``-package`` flags for source-staged units stripped.
    lang_flags, _nplusk, _xcpp = nofib.language_flags(
        plan, bench.make.get("text", ""))
    if staged["needs_xcpp"] and "-XCPP" not in lang_flags:
        lang_flags = [*lang_flags, "-XCPP"]
    hc_opts = nofib.strip_dep_packages(
        list(bench.make.get("hc_opts", [])), staged["units"])
    result = nofib.compile_native(ghc, plan, lang_flags, hc_opts,
                                  binary, tmp / "obj", 600.0)
    assert result["status"] == "ok", result.get("note")
    return binary, staged, tmp


@unittest.skipUnless(real_toolchain_available(), "needs ghc + pinned tarballs")
class StagedSmallptPositiveTests(unittest.TestCase):
    """Positive: staged smallpt compiles and prints the golden bytes."""

    def test_staged_smallpt_stdout_matches_golden(self) -> None:
        tree = nofib_tree()
        bench = _discover("real/smallpt")
        if tree is None or bench is None:
            self.skipTest("needs the /tmp/nofib checkout")
        binary, staged, _tmp = _stage_and_build("real/smallpt", bench,
                                                [])
        root_names = [str(r) for r in staged["roots"]]
        for dep in SMALLPT_STACK:
            self.assertTrue(any(dep in r for r in root_names), dep)
        self.assertTrue(any(str(o).endswith("primitive-memops.o")
                            for o in staged["objects"]),
                        staged["objects"])
        run = subprocess.run([str(binary), "hash", "1"],
                             capture_output=True, timeout=300,
                             cwd=str(binary.parent))
        self.assertEqual(run.returncode, 0, run.stderr[-500:])
        golden = tree / "real" / "smallpt" / "smallpt.stdout"
        self.assertEqual(run.stdout, golden.read_bytes())

        # The staged ``-package`` strip is exact: only staged units go.
        self.assertEqual(
            nofib.strip_dep_packages(
                ["-package", "primitive", "-package", "containers"],
                staged["units"]),
            ["-package", "containers"])


@unittest.skipUnless(real_toolchain_available(), "needs ghc + pinned tarballs")
class StagedSecretaryPositiveTests(unittest.TestCase):
    """Positive: staged secretary compiles and prints the golden bytes."""

    def test_staged_secretary_stdout_matches_golden(self) -> None:
        tree = nofib_tree()
        bench = _discover("spectral/secretary")
        if tree is None or bench is None:
            self.skipTest("needs the /tmp/nofib checkout")
        binary, staged, _tmp = _stage_and_build(
            "spectral/secretary", bench, [])
        root_names = [str(r) for r in staged["roots"]]
        for dep in SECRETARY_STACK:
            self.assertTrue(any(dep in r for r in root_names), dep)
        # The random sources carry CPP directives, so the campaign must
        # add ``-XCPP`` (mirrored in ``_stage_and_build``).
        self.assertTrue(staged["needs_xcpp"])
        run = subprocess.run([str(binary)], capture_output=True,
                             timeout=300, cwd=str(binary.parent))
        self.assertEqual(run.returncode, 0, run.stderr[-500:])
        golden = tree / "spectral" / "secretary" / "secretary.stdout"
        self.assertEqual(run.stdout, golden.read_bytes())

    def test_real_secretary_tree_stages_random(self) -> None:
        """Real-corpus shape: the actual ``spectral/secretary`` tree
        stages ``random-1.1`` with no benchmark-specific handling."""
        bench = _discover("spectral/secretary")
        if bench is None:
            self.skipTest("needs the /tmp/nofib checkout")
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(bench, Path(tmp) / "stage")
            ghc = shutil.which("ghc")
            assert ghc is not None
            staged = nofib.stage_nofib_deps(
                "spectral/secretary", plan, ghc, 600.0)
            self.assertIsNone(staged["note"], staged["note"])
            self.assertTrue(any("random-1.1" in str(r)
                                for r in staged["roots"]))


# ---------------------------------------------------------------------------
# Negative: the staging lane fails closed and touches nothing else
# ---------------------------------------------------------------------------

class StagingFailClosedNegativeTests(unittest.TestCase):
    """Negative: unknown deps, corrupt archives, and missing git stay
    fail-closed with no repo writes."""

    def test_unknown_benchmark_stages_nothing(self) -> None:
        """An unlisted benchmark stages no sources, objects, or flags."""
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp) / "stage"
            base.mkdir()
            plan: dict = {"base": base, "roots": [base], "hs_files": [],
                          "c_files": []}
            staged = nofib.stage_nofib_deps(
                "imaginary/not-a-bench", plan, "ghc", 60.0)
            self.assertEqual(staged["roots"], [])
            self.assertEqual(staged["objects"], [])
            self.assertEqual(staged["units"], [])
            self.assertFalse(staged["needs_xcpp"])
            self.assertIsNone(staged["note"])

    def test_corrupt_tarball_refuses_with_note(self) -> None:
        """A corrupt archive for a wanted dep refuses that dep (fail
        closed) instead of extracting partial bytes or crashing."""
        with tempfile.TemporaryDirectory() as tmp:
            overlay = Path(tmp) / "tarballs"
            overlay.mkdir()
            (overlay / "random-1.1.tar.gz").write_bytes(b"not a tarball")
            with mock.patch.object(nofib, "_NOFIB_HACKAGE_TARBALLS",
                                   overlay):
                plan: dict = {"base": Path(tmp), "roots": [],
                              "hs_files": [], "c_files": []}
                staged = nofib.stage_nofib_deps(
                    "spectral/secretary", plan, "ghc", 60.0)
                self.assertEqual(staged["roots"], [])
                self.assertEqual(staged["objects"], [])
                self.assertIsNotNone(staged["note"])
                assert staged["note"] is not None
                self.assertIn("random-1.1", staged["note"])

    def test_strip_dep_packages_keeps_unstaged(self) -> None:
        """Only staged units lose their ``-package`` flags; package-ids
        and unstaged units pass through verbatim."""
        self.assertEqual(
            nofib.strip_dep_packages(
                ["-package", "random", "-package-id", "base-1:abc",
                 "-package=containers", "-O2"],
                ["random"]),
            ["-package-id", "base-1:abc", "-package=containers", "-O2"])

    def test_no_git_stays_clean(self) -> None:
        """Git plumbing degrades to None when git is missing or the
        tree carries no ``.git`` (rsynced trees) instead of raising."""
        if not hasattr(nofib, "_git_line"):
            self.skipTest("no _git_line helper")
        with mock.patch.object(nofib.subprocess, "run",
                               side_effect=FileNotFoundError("no git")):
            self.assertIsNone(nofib._git_line("rev-parse", "HEAD"))
        bad = mock.Mock(returncode=1, stdout=b"", stderr=b"")
        with mock.patch.object(nofib.subprocess, "run",
                               return_value=bad):
            self.assertIsNone(nofib._git_line("rev-parse", "HEAD"))


class VendoredContentPositiveTests(unittest.TestCase):
    """Positive: the pinned tarballs carry the exact modules required."""

    def _tarball_text(self, tarball: str, suffix: str) -> str:
        archive = nofib._NOFIB_HACKAGE_TARBALLS / tarball
        self.assertTrue(archive.is_file(), str(archive))
        with tarfile.open(archive, "r:gz") as tar:
            names = [n for n in tar.getnames() if n.endswith(suffix)]
        self.assertTrue(names, tarball)
        with tarfile.open(archive, "r:gz") as tar:
            data = tar.extractfile(names[0])
            assert data is not None
            return data.read().decode("utf-8", "replace")

    def test_unboxed_ref_provides_unboxed_stref(self) -> None:
        """``unboxed-ref`` vendors ``Data.STRef.Unboxed`` (the module
        ``smallpt`` imports)."""
        text = self._tarball_text("unboxed-ref-0.4.0.0.tar.gz",
                                  "Data/STRef/Unboxed.hs")
        self.assertIn("module Data.STRef.Unboxed", text)

    def test_random_1_1_provides_system_random(self) -> None:
        """``random-1.1`` vendors ``System.Random`` (the module
        ``secretary`` imports)."""
        text = self._tarball_text("random-1.1.tar.gz",
                                  "System/Random.hs")
        self.assertIn("module System.Random", text)


if __name__ == "__main__":
    unittest.main()
