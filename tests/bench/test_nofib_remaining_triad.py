# SPDX-License-Identifier: Apache-2.0
"""NoFib remaining-4 triage triad: job-0663 ``114/118`` verdict locks.

INV-QUAL-007 triad for the four blocked programs in job-0663 (114/118 ok;
``real/`` 33/35):

* ``spectral/secretary``, ``real/smallpt``, ``real/ben-raytrace`` all
  failed as ``blocked: compile-failed`` (``native-compile-failed``:
  ``Could not find module`` for ``System.Random`` / ``Data.STRef.Unboxed``
  / ``System.Random.Stateful`` — the bare oracle toolchain ships no such
  units). All three are unblocked at HEAD by the pinned vendored Hackage
  SRC_DEPS staging in ``scripts/run_nofib.py`` (``_NOFIB_SRC_DEPS``):
  identical ``.hs`` sources on ``-i`` for both compilers with the
  unsatisfiable ``-package`` flags stripped. The regression legs below
  replay the exact job-0663 failure shape (unstaged probe fails with the
  GHC-87110 ``Could not find module`` error) and the repaired shape
  (staged probes compile, link, and run) against the real pinned
  tarballs and the real oracle GHC.
* ``shootout/fannkuch-redux`` (``blocked: jvm-run-failed``, ``status=4``)
  is a genuine upstream out-of-bounds read (1 byte past ``allocaArray``,
  see ``upstream/issues/1.md``) that the strict RTS span check refuses
  deterministically. It has no runner escape hatch — no vendored deps, no
  support exports, no frontend-opt override — and stays blocked by design
  (INV-TEST-003: the bounds check is never weakened to pass it).

Every group carries regression (exact failing-first shape), positive
(valid boundary/real-corpus behavior), and negative (refusal/adversarial,
fail-closed) coverage. Heavy legs are gated on the real toolchain
(``ghc`` + pinned store tarballs) and stay hermetic (fixture trees under
``tempfile.TemporaryDirectory``, no repo writes, no network).
"""
from __future__ import annotations

import io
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


#: The exact job-0663 blocked set: three native-compile failures (missing
#: SRC_DEPS units) plus the fannkuch-redux UB run failure.
JOB0663_COMPILE_BLOCKED = (
    "spectral/secretary",
    "real/smallpt",
    "real/ben-raytrace",
)
JOB0663_RUN_BLOCKED = "shootout/fannkuch-redux"


# ---------------------------------------------------------------------------
# Regression: exact job-0663 shapes (fail before / pass after, or pin blocked)
# ---------------------------------------------------------------------------

class RemainingFourAccountingTests(unittest.TestCase):
    """Regression: the blocked set and its wiring stay exactly as triaged."""

    def test_dep_key_set_is_exactly_the_three_compile_blocked(self) -> None:
        """Only the three job-0663 compile-blocked benchmarks stage
        vendored sources — no wider per-benchmark special-casing."""
        self.assertEqual(set(nofib._NOFIB_SRC_DEPS),
                         set(JOB0663_COMPILE_BLOCKED))

    def test_fannkuch_redux_has_no_runner_escape_hatch(self) -> None:
        """The UB program rides no vendored deps, no support exports, and
        no frontend-opt override on either spelling (full or bare)."""
        bench_id = JOB0663_RUN_BLOCKED
        self.assertEqual(nofib.nofib_deps_for(bench_id), [])
        self.assertNotIn(bench_id, nofib._NOFIB_SRC_DEPS)
        self.assertNotIn("fannkuch-redux", nofib._NOFIB_SRC_DEPS)
        self.assertNotIn(bench_id, nofib._SUPPORT_EXPORTS)
        self.assertNotIn("fannkuch-redux", {
            key.split("/")[-1] for key in nofib._SUPPORT_EXPORTS})
        self.assertNotIn(bench_id, nofib._FRONTEND_OPT_OVERRIDES)
        self.assertNotIn("fannkuch-redux", nofib._FRONTEND_OPT_OVERRIDES)
        self.assertEqual(nofib.frontend_opt_for(bench_id), "-O1")

    def test_no_frontend_opt_overrides_anywhere(self) -> None:
        """INV-QUAL-006: no benchmark gets a private optimization level —
        the frontend compiles every program at the same ``-O1``."""
        self.assertEqual(nofib._FRONTEND_OPT_OVERRIDES, {})

    def test_real_pair_and_bare_name_fallback(self) -> None:
        """``real/`` 33/35 pair maps exactly; bare ``--only`` names keep
        the same wiring as the full ``category/name`` ids."""
        self.assertEqual(nofib.nofib_deps_for("real/smallpt"),
                         ["unboxed-ref-0.4.0.0", "primitive-0.9.1.0"])
        self.assertEqual(nofib.nofib_deps_for("real/ben-raytrace"),
                         ["random-1.2.1.3", "splitmix-0.1.3.2",
                          "parallel-3.2.2.0", "primitive-0.9.1.0"])
        for bench_id in JOB0663_COMPILE_BLOCKED:
            bare = bench_id.split("/")[-1]
            self.assertEqual(nofib.nofib_deps_for(bare),
                             nofib.nofib_deps_for(bench_id), bare)

    @unittest.skipUnless(real_toolchain_available(),
                         "needs ghc + pinned nofib dep tarballs")
    def test_secretary_missing_module_before_and_staged_after(self) -> None:
        """The exact job-0663 ``secretary`` shape: ``import System.Random``
        with no staged roots fails with GHC-87110 ``Could not find
        module`` (fails before); the same probe against the staged
        ``random-1.1`` roots compiles, links, and runs (passes after)."""
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        src = ("module Main where\n"
               "import System.Random\n"
               "main :: IO ()\n"
               "main = print (take 1 (randoms (mkStdGen 7) :: [Int]))\n")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            main = tmpdir / "ProbeSec.hs"
            main.write_text(src, encoding="utf-8")
            bare_argv = [ghc, "--make", "-O1", "-main-is", "Main.main",
                         str(main), "-o", str(tmpdir / "probe-bare")]
            bare = subprocess.run(bare_argv, cwd=str(tmpdir),
                                  capture_output=True, text=True, timeout=300)
            self.assertNotEqual(bare.returncode, 0)
            self.assertRegex(bare.stderr,
                             r"Could not find module .?System\.Random.?")
            base = tmpdir / "stage"
            base.mkdir()
            plan = {"base": base, "roots": [base], "hs_files": [],
                    "c_files": []}
            staged = nofib.stage_nofib_deps(
                "spectral/secretary", plan, ghc, 300.0)
            self.assertIsNone(staged["note"])
            self.assertEqual(staged["units"], ["random"])
            argv = [ghc, "--make", "-O1",
                    *[f"-i{root}" for root in plan["roots"]],
                    "-XCPP", "-main-is", "Main.main",
                    str(main), "-o", str(tmpdir / "probe-staged")]
            proc = subprocess.run(argv, cwd=str(tmpdir), capture_output=True,
                                  text=True, timeout=600)
            self.assertEqual(proc.returncode, 0,
                             proc.stderr[-2000:])
            run = subprocess.run([str(tmpdir / "probe-staged")],
                                 capture_output=True, text=True, timeout=120)
            self.assertEqual(run.returncode, 0)
            self.assertTrue(run.stdout.strip().startswith("["))


# ---------------------------------------------------------------------------
# Regression: the bare-name fallback contract actually holds (general fix)
# ---------------------------------------------------------------------------

class BenchEntryFallbackTests(unittest.TestCase):
    """Regression: ``_bench_entry`` honors the documented bare-name
    fallback uniformly. Before the fix, every per-benchmark lookup only
    matched literal keys, so a bare id (``secretary``) or a group-child
    id never resolved its ``"<category>/<name>"`` entry and the
    benchmark silently staged nothing."""

    def test_full_id_beats_bare_key_beats_suffix(self) -> None:
        mapping = {"a/x": [1], "x": [2]}
        self.assertEqual(nofib._bench_entry(mapping, "a/x", [0]), [1])
        self.assertEqual(nofib._bench_entry(mapping, "x", [0]), [2])
        self.assertEqual(nofib._bench_entry(mapping, "b/x", [0]), [2])

    def test_unique_suffix_match_resolves_real_maps(self) -> None:
        """Positive: bare ids resolve through every production map with
        no per-benchmark code."""
        self.assertEqual(nofib.nofib_deps_for("secretary"), ["random-1.1"])
        self.assertEqual(nofib.nofib_deps_for("smallpt"),
                         ["unboxed-ref-0.4.0.0", "primitive-0.9.1.0"])
        self.assertEqual(nofib.nofib_deps_for("ben-raytrace"),
                         ["random-1.2.1.3", "splitmix-0.1.3.2",
                          "parallel-3.2.2.0", "primitive-0.9.1.0"])
        self.assertEqual(nofib.jvm_heap_for("FS"), "-Xmx8g")
        self.assertEqual(nofib.jvm_heap_for("real/eff/FS"), "-Xmx8g")
        self.assertEqual(nofib.jvm_heap_for("imaginary/fib"), "-Xmx1g")
        self.assertEqual(nofib.frontend_opt_for("imaginary/fib"), "-O1")

    def test_ambiguous_basename_fails_closed(self) -> None:
        """Negative: two keys sharing a basename never guess — the
        lookup returns the default, so no benchmark inherits another's
        deps, exports, heap, or opt level."""
        mapping = {"a/x": [1], "b/x": [2]}
        self.assertEqual(nofib._bench_entry(mapping, "c/x", [0]), [0])
        self.assertEqual(nofib._bench_entry(mapping, "x", [0]), [0])

    def test_unknown_basename_returns_default(self) -> None:
        """Negative: an unlisted benchmark resolves to the default on
        every map (no staging, default heap, default opt level)."""
        self.assertEqual(nofib.nofib_deps_for("spectral/unknown-bench"), [])
        self.assertEqual(nofib.jvm_heap_for("spectral/unknown-bench"),
                         "-Xmx1g")
        self.assertEqual(nofib.frontend_opt_for("spectral/unknown-bench"),
                         "-O1")


# ---------------------------------------------------------------------------
# Positive: the remaining dep stacks compile, link, and run for real
# ---------------------------------------------------------------------------

@unittest.skipUnless(real_toolchain_available(),
                     "needs ghc + pinned nofib dep tarballs")
class RemainingStacksPositiveTests(unittest.TestCase):
    """Positive: the ``real/`` 33/35 pair's import lines resolve through
    the staged roots exactly as the campaign compiles them."""

    def stage_and_probe(self, tmpdir: Path, bench_id: str, src: str,
                        extra_argv: list[str] | None = None) -> str:
        """Stage ``bench_id`` deps, compile ``src`` like the campaign
        (``-O1``, staged ``-i`` roots, ``-XCPP`` when staged deps need
        it), link, run, and return stdout."""
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        base = tmpdir / "stage"
        base.mkdir(parents=True, exist_ok=True)
        main = tmpdir / "Probe.hs"
        main.write_text(src, encoding="utf-8")
        plan = {"base": base, "roots": [base], "hs_files": [],
                "c_files": []}
        staged = nofib.stage_nofib_deps(bench_id, plan, ghc, 300.0)
        self.assertIsNone(staged["note"], staged["note"])
        argv = [ghc, "--make", "-O1",
                *[f"-i{root}" for root in plan["roots"]]]
        if staged["needs_xcpp"]:
            argv.append("-XCPP")
        argv += ["-main-is", "Main.main", str(main),
                 "-o", str(tmpdir / "probe")]
        argv += [str(obj) for obj in plan["c_files"]]
        if extra_argv:
            argv += extra_argv
        proc = subprocess.run(argv, cwd=str(tmpdir), capture_output=True,
                              text=True, timeout=600)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        run = subprocess.run([str(tmpdir / "probe")], capture_output=True,
                             text=True, timeout=120)
        self.assertEqual(run.returncode, 0, run.stderr[-500:])
        return run.stdout.strip()

    def test_smallpt_unboxed_ref_end_to_end(self) -> None:
        """``real/smallpt``: ``Data.STRef.Unboxed`` resolves via the
        staged ``unboxed-ref`` + ``primitive`` stack (incl. the
        precompiled ``primitive-memops.o`` link)."""
        with tempfile.TemporaryDirectory() as tmp:
            out = self.stage_and_probe(
                Path(tmp), "real/smallpt",
                "module Main where\n"
                "import Data.STRef.Unboxed\n"
                "main :: IO ()\n"
                "main = print (0 :: Int)\n")
            self.assertEqual(out, "0")

    def test_ben_raytrace_stack_end_to_end(self) -> None:
        """``real/ben-raytrace``: ``System.Random`` + ``Stateful`` +
        ``Control.Parallel`` resolve via the staged 1.2-era stack."""
        with tempfile.TemporaryDirectory() as tmp:
            out = self.stage_and_probe(
                Path(tmp), "real/ben-raytrace",
                "module Main where\n"
                "import System.Random\n"
                "import System.Random.Stateful\n"
                "import Control.Parallel.Strategies\n"
                "main :: IO ()\n"
                "main = print (length (parMap rseq id [1, 2, 3] :: [Int]))\n")
            self.assertEqual(out, "3")

    def test_staged_roots_shared_by_both_compilers(self) -> None:
        """Staged roots extend the plan (both compilers take the same
        ``-i`` roots) and every staged object exists for the native
        link and the user dylib."""
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            base = tmpdir / "stage"
            base.mkdir()
            plan = {"base": base, "roots": [base], "hs_files": [],
                    "c_files": []}
            for bench_id in JOB0663_COMPILE_BLOCKED:
                staged = nofib.stage_nofib_deps(bench_id, plan, ghc, 300.0)
                self.assertIsNone(staged["note"], bench_id)
                self.assertTrue(staged["roots"], bench_id)
                for root in staged["roots"]:
                    self.assertTrue(Path(root).is_dir(), str(root))
                for obj in staged["objects"]:
                    self.assertTrue(Path(obj).is_file(), str(obj))
                self.assertTrue(staged["needs_xcpp"], bench_id)


class RemainingStripPositiveTests(unittest.TestCase):
    """Positive: package-flag stripping matches exactly, never by prefix."""

    def test_staged_units_strip_exact_only(self) -> None:
        """Upstream ``-package`` names are unversioned, but a versioned or
        prefixed unit must survive: stripping is exact-match only."""
        self.assertEqual(
            nofib.strip_dep_packages(["-package", "random"], ["random"]),
            [])
        self.assertEqual(
            nofib.strip_dep_packages(
                ["-package", "random-1.2.1.3"], ["random"]),
            ["-package", "random-1.2.1.3"])
        self.assertEqual(
            nofib.strip_dep_packages(["-package", "randomfoo"], ["random"]),
            ["-package", "randomfoo"])
        self.assertEqual(
            nofib.strip_dep_packages(
                ["-package-id", "random-1.2.1.3-abcdef"], ["random"]),
            ["-package-id", "random-1.2.1.3-abcdef"])


# ---------------------------------------------------------------------------
# Negative: triage verdicts fail closed, never half-wired or smuggled
# ---------------------------------------------------------------------------

class RemainingFailClosedNegativeTests(unittest.TestCase):
    """Negative: unknown/corrupt inputs and the UB program fail closed."""

    def test_unlisted_benchmark_stages_nothing(self) -> None:
        """``fannkuch-redux`` (and any unlisted benchmark) stages no
        sources, no objects, no flags: the plan is byte-for-byte the
        pre-vendoring plan, so the original verdict stands."""
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp) / "stage"
            base.mkdir()
            plan = {"base": base, "roots": [base], "hs_files": [],
                    "c_files": []}
            staged = nofib.stage_nofib_deps(
                JOB0663_RUN_BLOCKED, plan, "ghc", 60.0)
            self.assertEqual(staged["roots"], [])
            self.assertEqual(staged["objects"], [])
            self.assertEqual(staged["units"], [])
            self.assertFalse(staged["needs_xcpp"])
            self.assertIsNone(staged["note"])
            self.assertEqual(plan["roots"], [base])
            self.assertEqual(plan["c_files"], [])

    def test_corrupt_tarball_refused(self) -> None:
        """A corrupt (non-gzip) archive fails closed: no roots, a note,
        and the plan untouched — never a half-extracted source tree."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            store = tmpdir / "store"
            store.mkdir()
            (store / "random-1.1.tar.gz").write_bytes(b"not a gzip file")
            base = tmpdir / "stage"
            base.mkdir()
            plan = {"base": base, "roots": [base], "hs_files": [],
                    "c_files": []}
            with mock.patch.object(nofib, "_NOFIB_HACKAGE_TARBALLS", store):
                staged = nofib.stage_nofib_deps(
                    "spectral/secretary", plan, "ghc", 60.0)
            self.assertEqual(staged["roots"], [])
            self.assertIsNotNone(staged["note"])
            self.assertEqual(plan["roots"], [base])
            self.assertEqual(plan["c_files"], [])

    def test_symlink_member_refused(self) -> None:
        """An archive smuggling a symlink member is refused whole: no
        extracted tree may reach the compile plan."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            archive = tmpdir / "link.tar.gz"
            with tarfile.open(archive, "w:gz") as tar:
                data = b"module M where\n"
                info = tarfile.TarInfo("pkg/M.hs")
                info.size = len(data)
                tar.addfile(info, io.BytesIO(data))
                link = tarfile.TarInfo("pkg/evil.hs")
                link.type = tarfile.SYMTYPE
                link.linkname = "/etc/passwd"
                tar.addfile(link)
            with mock.patch.dict(
                    nofib._NOFIB_DEP_SOURCES,
                    {"linked": {"tarball": "link.tar.gz", "hs_subdir": "",
                                "c_sources": [], "units": ["linked"]}}):
                store = tmpdir / "store"
                store.mkdir()
                shutil.copy(archive, store / "link.tar.gz")
                with mock.patch.object(nofib, "_NOFIB_HACKAGE_TARBALLS",
                                        store):
                    self.assertIsNone(
                        nofib._extract_dep_tarball("linked",
                                                   tmpdir / "out"))

    def test_empty_tarball_refused(self) -> None:
        """An archive with no members extracts nothing: ``None`` root,
        never an empty source root on the ``-i`` path."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            archive = tmpdir / "empty.tar.gz"
            with tarfile.open(archive, "w:gz"):
                pass
            with mock.patch.dict(
                    nofib._NOFIB_DEP_SOURCES,
                    {"empty": {"tarball": "empty.tar.gz", "hs_subdir": "",
                               "c_sources": [], "units": ["empty"]}}):
                store = tmpdir / "store"
                store.mkdir()
                shutil.copy(archive, store / "empty.tar.gz")
                with mock.patch.object(nofib, "_NOFIB_HACKAGE_TARBALLS",
                                        store):
                    self.assertIsNone(
                        nofib._extract_dep_tarball("empty", tmpdir / "out"))


if __name__ == "__main__":
    unittest.main()
