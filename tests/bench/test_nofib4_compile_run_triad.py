# SPDX-License-Identifier: Apache-2.0
"""NoFib-4 compile/run triad: ben-raytrace random-1.3.1 bump + sorting
argv seeding + nofib-common helper staging.

INV-QUAL-007 triad for the lane-4 fixes (``ben-raytrace``/``smallpt`` /
``secretary`` compile-blocked, ``fannkuch-redux`` jvm-run-failed,
``sorting`` native-compile-failed):

* ``real/ben-raytrace`` failed ``native-compile-failed`` even with deps
  staged: its ``SamplerMonad/Naive.hs`` implements ``uniformByteArrayM``,
  a ``StatefulGen`` method that ``random-1.2.1.3`` does not declare
  (``GHC-54721`` ``'uniformByteArrayM' is not a (visible) method of
  class 'StatefulGen'``, reproduced locally in ``/tmp/nofib4-repro.json``
  against both the 9.14.1-era and the current nofib trees, whose
  ``Naive.hs`` is identical). ``random-1.3.1`` declares the method (with
  a default, so 1.2-era instances keep compiling) and its dependency
  closure (``splitmix-0.1.3.2``, boot libs) is already pinned. The fix
  retires the unsatisfiable 1.2 pin for the pinned 1.3.1 fetchurl: no
  stubs, no reimplementation, no benchmark-specific codegen.
* ``spectral/sorting`` failed ``native-compile-failed`` on the observed
  host (``GHC-87110`` ``Could not find module 'NofibUtils'``, recorded in
  ``/tmp/nofib4-sorting.json``): upstream ``mk/boilerplate.mk`` compiles
  ``$(TOP)/nofib-common/*.hs`` as ``EXTRA_SRCS`` of every benchmark, but
  the harness only pulled missing modules from the benchmark's parent
  directory, so the tree-level helper never staged. The general fix
  stages any still-missing wanted module found under an ancestor's
  ``nofib-common/`` as an explicit source: no benchmark or module names,
  absent helpers keep the missing-module verdict. Separately, sorting's
  ``*_OPTS`` name the input file (``Main.hs``/``Sort.hs``), which
  :py:func:`farm_entries` excludes as a source, so with no other data
  both sides would run in the empty ``sandbox-work`` directory and
  ``openFile`` would fail. The general fix seeds per-fork run
  directories whenever an argv token names a file in the staged tree
  (:py:func:`argv_staged_inputs`): no benchmark names, no suffix
  special-casing, byte-identical inputs for both sides.
* ``shootout/fannkuch-redux`` stays blocked by design (genuine 1-byte
  upstream out-of-bounds read, ``upstream/issues/1.md``; the RTS span
  check stays intact per INV-TEST-003): neither mechanism may touch it.

Every group carries regression (exact failing-first shape), positive
(valid boundary/real-corpus behavior), and negative
(refusal/adversarial, fail-closed) coverage. Heavy legs are gated on the
real toolchain (``ghc`` + pinned store tarballs) and stay hermetic
(fixture trees under ``tempfile.TemporaryDirectory``, no repo writes, no
network).
"""
from __future__ import annotations

import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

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


#: Post-fix ben-raytrace stack (the retired 1.2 pin is gone everywhere).
RAYTRACE_STACK = [
    "random-1.3.1",
    "splitmix-0.1.3.2",
    "parallel-3.2.2.0",
    "primitive-0.9.1.0",
]


# ---------------------------------------------------------------------------
# Regression: the retired pin and the repaired shapes
# ---------------------------------------------------------------------------

class RaytracePinRegressionTests(unittest.TestCase):
    """Regression: the unsatisfiable 1.2 pin is fully retired."""

    def test_dep_table_retires_random_1_2(self) -> None:
        """``random-1.2.1.3`` names no table entry anymore: the pin that
        can never satisfy ``Naive.hs`` (``GHC-54721`` before) is gone."""
        self.assertNotIn("random-1.2.1.3", nofib._NOFIB_DEP_SOURCES)
        self.assertEqual(nofib.nofib_deps_for("real/ben-raytrace"),
                         RAYTRACE_STACK)
        self.assertEqual(nofib.nofib_deps_for("ben-raytrace"),
                         RAYTRACE_STACK)

    def test_vendored_1_3_1_declares_uniformByteArrayM(self) -> None:
        """The vendored 1.3.1 tree declares ``uniformByteArrayM`` as a
        ``StatefulGen`` method with a default (the exact missing piece)."""
        archive = (nofib._NOFIB_HACKAGE_TARBALLS / "random-1.3.1.tar.gz")
        self.assertTrue(archive.is_file(), str(archive))
        with tarfile.open(archive, "r:gz") as tar:
            names = tar.getnames()
        internal = [n for n in names
                    if n.endswith("System/Random/Internal.hs")]
        self.assertEqual(len(internal), 1, names[:5])
        with tarfile.open(archive, "r:gz") as tar:
            text = tar.extractfile(internal[0]).read().decode("utf-8")
        self.assertIn("uniformByteArrayM ::", text)
        self.assertIn("default uniformByteArrayM ::", text)


class SortingArgvRegressionTests(unittest.TestCase):
    """Regression: the sorting run-cwd gap and its general repair."""

    def _sorting_like_base(self, tmpdir: Path) -> Path:
        base = tmpdir / "stage"
        base.mkdir()
        (base / "Main.hs").write_text("module Main where\nmain = print 1\n",
                                      encoding="utf-8")
        (base / "Sort.hs").write_text("module Sort where\n",
                                      encoding="utf-8")
        (base / "sorting.faststdout").write_text("x\n", encoding="utf-8")
        return base

    def test_farm_excludes_argv_named_sources(self) -> None:
        """The gap, pinned: ``farm_entries`` excludes ``.hs`` sources, so
        a program naming its input on argv farms nothing and (before the
        fix) ran in the empty ``sandbox-work`` directory."""
        with tempfile.TemporaryDirectory() as tmp:
            base = self._sorting_like_base(Path(tmp))
            plan = {"base": base, "roots": [base], "hs_files": [],
                    "c_files": []}
            self.assertEqual(nofib.farm_entries(plan), [])

    def test_argv_inputs_picks_staged_file(self) -> None:
        """The repair: ``argv_staged_inputs`` resolves the argv-named
        staged file on every speed (fast ``Main.hs``, norm/slow
        ``Sort.hs``) and nothing for data-less argvs."""
        with tempfile.TemporaryDirectory() as tmp:
            base = self._sorting_like_base(Path(tmp))
            self.assertEqual(
                nofib.argv_staged_inputs(["600", "Main.hs"], base),
                ["Main.hs"])
            self.assertEqual(
                nofib.argv_staged_inputs(["3000", "Sort.hs"], base),
                ["Sort.hs"])
            self.assertEqual(nofib.argv_staged_inputs(["10"], base), [])
            self.assertEqual(nofib.argv_staged_inputs(["hash", "1"], base),
                             [])


# ---------------------------------------------------------------------------
# Positive: the repaired paths work for real
# ---------------------------------------------------------------------------

@unittest.skipUnless(real_toolchain_available(),
                     "needs ghc + pinned nofib dep tarballs")
class RaytracePinPositiveTests(unittest.TestCase):
    """Positive: the 1.3.1 stack stages, compiles, links, and runs."""

    def test_naive_shaped_probe_end_to_end(self) -> None:
        """A ``Naive.hs``-shaped instance (``uniformWord64`` real,
        ``uniformShortByteString``/``uniformByteArrayM`` undefined, exactly
        like the benchmark) compiles against the staged 1.3.1 roots, links
        with the precompiled ``primitive-memops.o``, and runs."""
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        src = ("{-# LANGUAGE MultiParamTypeClasses #-}\n"
               "module Main where\n"
               "import System.Random.Stateful\n"
               "data G = G\n"
               "instance StatefulGen G IO where\n"
               "  uniformWord64 _ = return 0\n"
               "  uniformShortByteString = undefined\n"
               "  uniformByteArrayM = undefined\n"
               "main :: IO ()\n"
               "main = do\n"
               "  (uniformDouble01M G :: IO Double) >>= print\n"
               "  print (0 :: Int)\n")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            base = tmpdir / "stage"
            base.mkdir()
            main = tmpdir / "ProbeNaive.hs"
            main.write_text(src, encoding="utf-8")
            plan = {"base": base, "roots": [base], "hs_files": [],
                    "c_files": []}
            staged = nofib.stage_nofib_deps(
                "real/ben-raytrace", plan, ghc, 600.0)
            self.assertIsNone(staged["note"], staged["note"])
            root_names = [str(r) for r in staged["roots"]]
            for dep in ("random-1.3.1", "splitmix-0.1.3.2",
                        "parallel-3.2.2.0", "primitive-0.9.1.0"):
                self.assertTrue(any(dep in r for r in root_names), dep)
            argv = [ghc, "--make", "-O1",
                    *[f"-i{root}" for root in plan["roots"]]]
            if staged["needs_xcpp"]:
                argv.append("-XCPP")
            argv += ["-main-is", "Main.main", str(main),
                     "-o", str(tmpdir / "probe"),
                     "-outputdir", str(tmpdir / "obj")]
            argv += [str(obj) for obj in plan["c_files"]]
            proc = subprocess.run(argv, cwd=str(tmpdir),
                                  capture_output=True, text=True,
                                  timeout=600)
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            run = subprocess.run([str(tmpdir / "probe")],
                                 capture_output=True, text=True, timeout=120)
            self.assertEqual(run.returncode, 0, run.stderr[-500:])
            self.assertEqual(run.stdout.strip().split(), ["0.0", "0"])


class SortingArgvPositiveTests(unittest.TestCase):
    """Positive: the seeded run directory carries the argv-named input."""

    def test_seeded_dir_carries_argv_file_byte_identical(self) -> None:
        """``seed_run_dir`` replicates the staged base, so a run cwd
        seeded for ``argv_inputs`` serves the exact input bytes."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            base = tmpdir / "stage"
            base.mkdir()
            payload = "module Main where\nmain = print 600\n"
            (base / "Main.hs").write_text(payload, encoding="utf-8")
            plan = {"base": base, "roots": [base], "hs_files": [],
                    "c_files": []}
            self.assertEqual(
                nofib.argv_staged_inputs(["600", "Main.hs"], base),
                ["Main.hs"])
            dest = nofib.seed_run_dir(plan, tmpdir / "runs" / "run-jvm-0")
            served = dest / "Main.hs"
            self.assertTrue(served.is_file())
            self.assertEqual(served.read_text(encoding="utf-8"), payload)


def _nofib_common_fixture(tmpdir: Path, helper_import: str = "NofibUtils",
                          with_helper: bool = True) -> nofib.NofibBenchmark:
    """Fixture tree mimicking the upstream layout for helper staging.

    ``<tmp>/spectral/sorting-like/Main.hs`` imports ``helper_import``;
    ``<tmp>/nofib-common/NofibUtils.hs`` exists exactly when
    ``with_helper`` holds, mirroring ``$(TOP)/nofib-common``. Returns
    the benchmark record pointing at the sorting-like directory.
    """
    bench_dir = tmpdir / "spectral" / "sorting-like"
    bench_dir.mkdir(parents=True)
    (bench_dir / "Main.hs").write_text(
        f"module Main where\nimport {helper_import} (hash)\n"
        "main :: IO ()\nmain = print (hash \"600\")\n",
        encoding="utf-8")
    if with_helper:
        common = tmpdir / "nofib-common"
        common.mkdir()
        (common / "NofibUtils.hs").write_text(
            "module NofibUtils where\nhash :: String -> Int\nhash = length\n",
            encoding="utf-8")
    return nofib.NofibBenchmark(category="spectral", name="sorting-like",
                                directory=bench_dir, make={})


class NofibCommonStagingRegressionTests(unittest.TestCase):
    """Regression: tree-level helpers stage as explicit sources."""

    def test_missing_helper_stages_from_nofib_common(self) -> None:
        """The gap, pinned: a wanted module absent from the benchmark
        directory but present under an ancestor's ``nofib-common/``
        stages as an explicit ``hs_files`` entry (before the fix it
        stayed missing and both compilers failed with
        ``Could not find module``)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench = _nofib_common_fixture(tmpdir)
            plan = nofib.stage_benchmark(bench, tmpdir / "stage")
            names = [path.name for path in plan["hs_files"]]
            self.assertIn("NofibUtils.hs", names)
            self.assertTrue((plan["base"] / "NofibUtils.hs").is_file())

    def test_real_sorting_tree_stages_nofib_utils(self) -> None:
        """Real-corpus shape: the actual ``spectral/sorting`` tree stages
        ``NofibUtils.hs`` from its own ``nofib-common/`` with no
        benchmark-specific handling."""
        tree = Path("/tmp/nofib")
        bench_dir = tree / "spectral" / "sorting"
        if not (bench_dir / "Main.hs").is_file():
            self.skipTest("needs the /tmp/nofib checkout")
        bench = nofib.NofibBenchmark(category="spectral", name="sorting",
                                     directory=bench_dir, make={})
        with tempfile.TemporaryDirectory() as tmp:
            plan = nofib.stage_benchmark(bench, Path(tmp) / "stage")
            names = [path.name for path in plan["hs_files"]]
            self.assertIn("NofibUtils.hs", names)


class NofibCommonStagingNegativeTests(unittest.TestCase):
    """Negative: the helper rule stays narrow and fail-closed."""

    def test_absent_helper_stays_missing(self) -> None:
        """A wanted module present in neither the benchmark directory,
        its parent, nor any ``nofib-common/`` stays unstaged, so the
        compilers keep their original missing-module verdict."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench = _nofib_common_fixture(tmpdir, with_helper=False)
            plan = nofib.stage_benchmark(bench, tmpdir / "stage")
            names = [path.name for path in plan["hs_files"]]
            self.assertNotIn("NofibUtils.hs", names)
            self.assertEqual(names, ["Main.hs"])

    def test_dotted_and_unrelated_imports_untouched(self) -> None:
        """Dotted module names never consult ``nofib-common/``, and an
        unrelated helper already beside the benchmark is not duplicated
        or displaced by the tree-level one."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench_dir = tmpdir / "spectral" / "sorting-like"
            bench_dir.mkdir(parents=True)
            (bench_dir / "Main.hs").write_text(
                "module Main where\nimport Data.List (foldl')\n"
                "import NofibUtils (hash)\n"
                "main :: IO ()\nmain = print (hash [1])\n",
                encoding="utf-8")
            (bench_dir / "NofibUtils.hs").write_text(
                "module NofibUtils where\nhash :: [a] -> Int\nhash = length\n",
                encoding="utf-8")
            common = tmpdir / "nofib-common"
            common.mkdir()
            (common / "NofibUtils.hs").write_text(
                "module NofibUtils where\nhash :: [a] -> Int\nhash = const 0\n",
                encoding="utf-8")
            bench = nofib.NofibBenchmark(category="spectral",
                                         name="sorting-like",
                                         directory=bench_dir, make={})
            plan = nofib.stage_benchmark(bench, tmpdir / "stage")
            names = sorted(path.name for path in plan["hs_files"])
            self.assertEqual(names, ["Main.hs", "NofibUtils.hs"])
            staged = (plan["base"] / "NofibUtils.hs").read_text(
                encoding="utf-8")
            self.assertIn("length\n", staged)


# ---------------------------------------------------------------------------
# Negative: both mechanisms fail closed and touch nothing else
# ---------------------------------------------------------------------------

class NoFib4FailClosedNegativeTests(unittest.TestCase):
    """Negative: escapes refused, unknown deps stage nothing, fannkuch
    stays outside both mechanisms."""

    def test_argv_inputs_refuses_unsafe_tokens(self) -> None:
        """Option tokens, absolute paths, ``..`` escapes, missing names,
        and duplicates never become run inputs."""
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            (base / "Main.hs").write_text("x\n", encoding="utf-8")
            sub = base / "sub"
            sub.mkdir()
            (sub / "in.txt").write_text("y\n", encoding="utf-8")
            self.assertEqual(
                nofib.argv_staged_inputs(
                    ["-N2", "+RTS", "/etc/passwd", "../evil",
                     "missing.txt", "Main.hs", "Main.hs"], base),
                ["Main.hs"])
            self.assertEqual(
                nofib.argv_staged_inputs(["sub/in.txt"], base),
                ["sub/in.txt"])

    def test_argv_inputs_contained_despite_symlink(self) -> None:
        """A symlinked staged tree cannot smuggle an outside read: only
        paths resolving inside the base qualify."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            base = tmpdir / "stage"
            base.mkdir()
            outside = tmpdir / "outside.txt"
            outside.write_text("secret\n", encoding="utf-8")
            (base / "link.txt").symlink_to(outside)
            (base / "Main.hs").write_text("x\n", encoding="utf-8")
            self.assertNotIn("link.txt",
                             nofib.argv_staged_inputs(["link.txt"], base))
            self.assertEqual(
                nofib.argv_staged_inputs(["Main.hs"], base), ["Main.hs"])

    def test_unknown_benchmark_stages_nothing(self) -> None:
        """An unlisted benchmark stages no sources, objects, or flags."""
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp) / "stage"
            base.mkdir()
            plan = {"base": base, "roots": [base], "hs_files": [],
                    "c_files": []}
            staged = nofib.stage_nofib_deps(
                "imaginary/foo", plan, "ghc", 60.0)
            self.assertEqual(staged["roots"], [])
            self.assertEqual(staged["objects"], [])
            self.assertEqual(staged["units"], [])
            self.assertFalse(staged["needs_xcpp"])
            self.assertIsNone(staged["note"])

    def test_fannkuch_redux_outside_both_mechanisms(self) -> None:
        """``fannkuch-redux`` rides no vendored deps (locked blocked by
        design) and its argv (``["10"]``) names no staged file, so neither
        lane fix can unblock or perturb it."""
        self.assertEqual(nofib.nofib_deps_for("shootout/fannkuch-redux"), [])
        self.assertEqual(nofib.nofib_deps_for("fannkuch-redux"), [])
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            (base / "Main.hs").write_text("x\n", encoding="utf-8")
            self.assertEqual(nofib.argv_staged_inputs(["10"], base), [])


if __name__ == "__main__":
    unittest.main()
