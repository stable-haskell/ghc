# SPDX-License-Identifier: Apache-2.0
"""NoFib 118-closure triad: group staging, bare-name contract, GHC 9.14 verdicts.

INV-QUAL-007 triad for the ``wt-nofib-118-closure`` lane:

* Group-flag misclassification (fixed in ``scripts/run_nofib.py``):
  ``run_benchmark`` derived ``group`` from the parent ``Makefile``'s
  ``SUBDIRS``, but every *category* ``Makefile`` lists ``SUBDIRS``, so
  all 118 benchmarks staged group-shaped (``src/`` + a spare ``-i``
  root, silently shadowing any future category-level ``.hs`` helper
  into every stage). Fixed generally with
  :py:func:`run_nofib.is_group_child` (``"/" in bench.name``, mirroring
  :py:func:`run_nofib.discover_benchmarks` with no per-benchmark
  recognition and no tree I/O): leaves stage flat, ``hartel``-style
  children stay grouped.
* Bare-name contract repair (test-only): the uniform ``_bench_entry``
  fallback made bare ids resolve their unique ``"<category>/<name>"``
  entry, but ``test_nofib_118_fixes_triad`` still asserted the old
  stage-nothing shape and failed at HEAD. The stale expectation is
  repaired here (aligned with ``test_nofib_remaining_triad``, strictly
  stronger: bare names resolve instead of vanishing) and locked by the
  regression legs below.
* GHC 9.14 verdict accounting: the previously missing programs
  (``secretary`` / ``smallpt`` / ``ben-raytrace`` via vendored
  ``SRC_DEPS`` staging) compile and execute natively end-to-end, while
  ``real/scs`` (``Data.List.List`` vs ``Types.List`` ambiguity from the
  9.14 base), ``real/veritas`` (``forall`` as an export identifier,
  rejected under every 9.14 language standard), and
  ``shootout/fannkuch-redux`` (genuine 1-byte heap overrun, bounds
  check intact) stay ``blocked`` fail-closed: no upstream ``.hs`` is
  touched and no check is weakened to pass them (INV-TEST-003/004).

Heavy legs are gated on the real toolchain (``ghc`` + pinned store
tarballs + a nofib tree via ``$NOFIB_ROOT`` or Nix discovery) and stay
hermetic (fixture trees under ``tempfile``, no repo writes, no network).
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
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


def resolve_tree() -> Path | None:
    """Nofib tree: ``$NOFIB_ROOT`` first, else the pinned Nix discovery."""
    explicit = os.environ.get("NOFIB_ROOT")
    if explicit:
        candidate = Path(explicit)
        if (candidate / "imaginary").is_dir():
            return candidate
        if (candidate / "nofib" / "imaginary").is_dir():
            return candidate / "nofib"
        return None
    try:
        return nofib.discover_nofib_root(None)
    except FileNotFoundError:
        return None


def tree_available() -> bool:
    return resolve_tree() is not None


def real_toolchain_available() -> bool:
    return (ghc_available() and dep_tarballs_available()
            and tree_available())


def make_bench(directory: Path, name: str,
               category: str = "spectral") -> "nofib.NofibBenchmark":
    make = nofib._read_makefile_assignments(directory / "Makefile")
    return nofib.NofibBenchmark(
        category=category, name=name, directory=directory, make=make)


def write_category_tree(base: Path) -> tuple[Path, Path]:
    """Fixture: category ``Makefile`` with ``SUBDIRS`` + one leaf bench."""
    (base / "spec" / "leaf").mkdir(parents=True)
    (base / "spec" / "Makefile").write_text(
        "SUBDIRS = leaf\n", encoding="utf-8")
    leaf = base / "spec" / "leaf"
    (leaf / "Main.hs").write_text(
        "module Main where\nmain :: IO ()\nmain = putStrLn \"leaf\"\n",
        encoding="utf-8")
    (leaf / "Makefile").write_text("PROG = leaf\n", encoding="utf-8")
    return base / "spec", leaf


def write_group_tree(base: Path) -> tuple[Path, Path]:
    """Fixture: ``hartel``-style group with a shared parent companion."""
    (base / "spec" / "grp" / "wang").mkdir(parents=True)
    (base / "spec" / "grp" / "Makefile").write_text(
        "SUBDIRS = wang\n", encoding="utf-8")
    (base / "spec" / "grp" / "Shared.hs").write_text(
        "module Shared where\nshared :: Int\nshared = 1\n",
        encoding="utf-8")
    wang = base / "spec" / "grp" / "wang"
    (wang / "Main.hs").write_text(
        "module Main where\nimport Shared\n"
        "main :: IO ()\nmain = print (shared + 1)\n",
        encoding="utf-8")
    (wang / "Makefile").write_text("PROG = wang\n", encoding="utf-8")
    return base / "spec" / "grp", wang


# ---------------------------------------------------------------------------
# Regression: the group-flag defect (fails before the fix, passes after)
# ---------------------------------------------------------------------------

class GroupFlagRegressionTests(unittest.TestCase):
    """The old parent-``Makefile`` predicate misfires on every leaf."""

    def test_old_shape_grouped_every_leaf(self) -> None:
        """Exact pre-fix shape: the category ``Makefile`` carries
        ``SUBDIRS``, so the old predicate stages the leaf grouped."""
        with tempfile.TemporaryDirectory() as tmp:
            _spec, leaf = write_category_tree(Path(tmp))
            bench = make_bench(leaf, "leaf")
            old = bool(nofib._read_subdirs(leaf.parent / "Makefile"))
            self.assertTrue(old, "old predicate must misfire here")
            self.assertFalse(nofib.is_group_child(bench))

    def test_slashed_names_are_group_children(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            _grp, wang = write_group_tree(Path(tmp))
            bench = make_bench(wang, "grp/wang")
            self.assertTrue(nofib.is_group_child(bench))

    def test_bare_name_contract_resolves(self) -> None:
        """Locks the stale-test repair: bare ids resolve their unique
        entry instead of staging nothing (fails if reverted to ``[]``)."""
        self.assertEqual(nofib.nofib_deps_for("secretary"), ["random-1.1"])
        self.assertEqual(
            nofib.nofib_deps_for("smallpt"),
            ["unboxed-ref-0.4.0.0", "primitive-0.9.1.0"])
        self.assertEqual(nofib.nofib_deps_for("real/ben-raytrace"),
                         nofib.nofib_deps_for("ben-raytrace"))


# ---------------------------------------------------------------------------
# Positive: flat leaves, grouped children, real GHC 9.14 end-to-end
# ---------------------------------------------------------------------------

class GroupLayoutPositiveTests(unittest.TestCase):
    """Staging layouts match the campaign contract."""

    def test_leaf_stages_flat_with_one_root(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            _spec, leaf = write_category_tree(Path(tmp))
            bench = make_bench(leaf, "leaf")
            plan = nofib.stage_benchmark(
                bench, Path(tmp) / "stage",
                group=nofib.is_group_child(bench))
            assert plan["main"] is not None
            self.assertEqual(plan["main"].name, "Main.hs")
            self.assertEqual(plan["main"].parent, plan["base"])
            self.assertEqual(len(plan["roots"]), 1)

    def test_group_child_keeps_src_layout_and_companion(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            _grp, wang = write_group_tree(Path(tmp))
            bench = make_bench(wang, "grp/wang")
            plan = nofib.stage_benchmark(
                bench, Path(tmp) / "stage",
                group=nofib.is_group_child(bench))
            assert plan["main"] is not None
            self.assertEqual(plan["main"].parent.name, "src")
            self.assertEqual(len(plan["roots"]), 2)
            self.assertTrue((plan["roots"][1] / "Shared.hs").is_file())

    def test_leaf_ignores_category_level_helper(self) -> None:
        """A stray category-level ``.hs`` helper never enters a leaf
        stage (the shadowing hazard the old predicate left open)."""
        with tempfile.TemporaryDirectory() as tmp:
            spec, leaf = write_category_tree(Path(tmp))
            (spec / "Helper.hs").write_text(
                "module Helper where\n", encoding="utf-8")
            bench = make_bench(leaf, "leaf")
            plan = nofib.stage_benchmark(
                bench, Path(tmp) / "stage",
                group=nofib.is_group_child(bench))
            staged = [path.name for path in plan["hs_files"]]
            self.assertNotIn("Helper.hs", staged)
            self.assertEqual(plan["roots"], [plan["base"]])


@unittest.skipUnless(real_toolchain_available(),
                     "needs ghc + pinned dep tarballs + nofib tree")
class NativeEndToEndPositiveTests(unittest.TestCase):
    """The previously missing programs compile, link, and run natively.

    Mirrors ``run_benchmark``'s native path exactly (staging, vendored
    ``SRC_DEPS`` roots, the ``needs_xcpp`` merge, package stripping,
    ``-main-is``): the oracle is the real GHC 9.14 on ``PATH``.
    """

    def native_run(self, bench_id: str) -> tuple[bytes, bytes | None]:
        """Stage, compile ``-O1`` like the campaign, run fast, return
        ``(stdout, golden_or_None)``. Fails loudly on any defect."""
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        tree = resolve_tree()
        self.assertIsNotNone(tree)
        assert tree is not None
        bench = next(
            b for b in nofib.discover_benchmarks(tree)
            if f"{b.category}/{b.name}" == bench_id)
        stem = bench.directory.name
        _mode, args = nofib.resolve_speed_args(bench.make, "fast")
        prog_args, rts_args = nofib.split_rts_args(
            bench.make.get("prog_args", []))
        golden_path = nofib.golden_for(bench.directory, stem, "fast")
        stdin_path = nofib.stdin_for(
            bench.directory, stem, "fast", bench.make)
        golden = golden_path.read_bytes() if golden_path else None
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            plan = nofib.stage_benchmark(
                bench, tmpdir / "stage",
                group=nofib.is_group_child(bench))
            dep = nofib.stage_nofib_deps(bench_id, plan, ghc, 600.0)
            self.assertIsNone(dep["note"], bench_id)
            lang, _nn, nx = nofib.language_flags(
                plan, bench.make.get("text", ""))
            if dep["needs_xcpp"] and "-XCPP" not in lang:
                lang = [*lang, "-XCPP"]
            hc_opts = nofib.strip_dep_packages(
                list(bench.make.get("hc_opts", [])), dep["units"])
            out_bin = tmpdir / "program_native"
            compiled = nofib.compile_native(
                ghc, plan, lang, hc_opts, out_bin,
                tmpdir / "native-obj", 900.0)
            self.assertEqual(compiled["status"], "ok",
                             compiled.get("note", "")[-2000:])
            run_dir = nofib.seed_run_dir(plan, tmpdir / "run")
            argv = [str(out_bin),
                    *nofib.rts_args_for_native([*args, *prog_args],
                                               rts_args)]
            stdin_bytes = (stdin_path.read_bytes()
                           if stdin_path is not None else None)
            proc = subprocess.run(
                argv, cwd=str(run_dir), input=stdin_bytes,
                capture_output=True, timeout=900.0)
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            return proc.stdout, golden

    def test_secretary_end_to_end_matches_golden(self) -> None:
        """``spectral/secretary``: vendored ``random-1.1`` reproduces the
        pre-1.2 ``StdGen`` stream byte-identically against the golden."""
        stdout, golden = self.native_run("spectral/secretary")
        self.assertIsNotNone(golden)
        assert golden is not None
        self.assertEqual(stdout, golden)

    def test_smallpt_end_to_end_runs_deterministically(self) -> None:
        """``real/smallpt``: ``unboxed-ref`` + ``primitive`` (incl. the
        precompiled ``primitive-memops.o``) link and run cleanly
        (exit 0, deterministic stdout).

        The GHC 9.14 program emits no trailing newline while the
        era golden carries one (``golden == stdout + b"\\n"`` exactly):
        the campaign's byte-exact golden check therefore records
        ``blocked: golden-mismatch`` fail-closed (native-vs-JVM
        byte-identity is unaffected). The oracle is not weakened to
        pass it (INV-TEST-003); the divergence shape is locked here."""
        stdout, golden = self.native_run("real/smallpt")
        self.assertIsNotNone(golden)
        assert golden is not None
        self.assertEqual(stdout, b"42517.595058")
        self.assertEqual(golden, stdout + b"\n")

    def test_fannkuch_redux_end_to_end_matches_golden(self) -> None:
        """``shootout/fannkuch-redux`` runs cleanly natively (the
        1-byte overrun trips only the strict JVM RTS span check)."""
        stdout, golden = self.native_run("shootout/fannkuch-redux")
        self.assertIsNotNone(golden)
        assert golden is not None
        self.assertEqual(stdout, golden)

    def test_ben_raytrace_staged_tree_typechecks(self) -> None:
        """``real/ben-raytrace``: all 17 top-level modules plus the
        ``Random``/``SamplerMonad``/``Scene`` companions and the staged
        1.2-era stack resolve at ``-O1`` (``-fno-code`` keeps the leg
        fast; the full ``-O1`` link is campaign evidence)."""
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        tree = resolve_tree()
        self.assertIsNotNone(tree)
        assert tree is not None
        bench = next(
            b for b in nofib.discover_benchmarks(tree)
            if f"{b.category}/{b.name}" == "real/ben-raytrace")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            plan = nofib.stage_benchmark(
                bench, tmpdir / "stage",
                group=nofib.is_group_child(bench))
            dep = nofib.stage_nofib_deps(
                "real/ben-raytrace", plan, ghc, 600.0)
            self.assertIsNone(dep["note"])
            lang, _nn, _nx = nofib.language_flags(
                plan, bench.make.get("text", ""))
            if dep["needs_xcpp"] and "-XCPP" not in lang:
                lang = [*lang, "-XCPP"]
            hc_opts = nofib.strip_dep_packages(
                list(bench.make.get("hc_opts", [])), dep["units"])
            from compile_adapters import build_command
            argv = build_command(
                "native-ghc", tool=ghc, source=plan["main"],
                output=tmpdir / "o", opt="O1",
                include_dirs=plan["roots"])
            argv += nofib.native_unlit_flags(ghc, plan)
            argv += ["-main-is",
                     f"{nofib.main_module_of(plan['main'])}.main",
                     *lang, *hc_opts,
                     *[str(path) for path in plan["c_files"]],
                     "-fno-code"]
            proc = subprocess.run(
                argv, cwd=str(plan["main"].parent), capture_output=True,
                text=True, timeout=600.0)
            self.assertEqual(proc.returncode, 0,
                             proc.stderr[-2000:])


# ---------------------------------------------------------------------------
# Negative: GHC 9.14 source incompatibilities fail closed, never adapted
# ---------------------------------------------------------------------------

class FailClosedNegativeTests(unittest.TestCase):
    """The 9.14-blocked programs stay blocked: the harness reports the
    refusal instead of adapting sources or weakening a check."""

    def test_read_subdirs_missing_makefile_is_empty(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(
                nofib._read_subdirs(Path(tmp) / "Makefile"), [])

    def test_ambiguous_basename_fails_closed(self) -> None:
        mapping = {"a/x": [1], "b/x": [2]}
        self.assertEqual(nofib._bench_entry(mapping, "c/x", [0]), [0])
        self.assertEqual(nofib._bench_entry(mapping, "x", [0]), [0])

    @unittest.skipUnless(ghc_available(), "needs ghc")
    def test_veritas_forall_shape_refused(self) -> None:
        """Exact ``real/veritas`` shape: ``forall`` as an export
        identifier is a parse error under GHC 9.14 (every standard) —
        the campaign records ``compile-failed``, never a workaround."""
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "F.hs"
            src.write_text("module F(forall) where\nforall x = x\n",
                           encoding="utf-8")
            proc = subprocess.run(
                [ghc, "-fno-code", str(src)], cwd=tmp,
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("parse error", proc.stderr)

    @unittest.skipUnless(ghc_available(), "needs ghc")
    def test_scs_list_ambiguity_shape_refused(self) -> None:
        """Exact ``real/scs`` shape: the 9.14 base exports ``List`` from
        ``Data.List``, so an unqualified ``List`` against a local
        ``Types.List`` is ambiguous — ``compile-failed``, not a
        reinterpretation of either module."""
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            (tmpdir / "Types.hs").write_text(
                "module Types(List(..)) where\ndata List = Nil\n",
                encoding="utf-8")
            (tmpdir / "Main.hs").write_text(
                "module Main where\nimport Data.List\nimport Types\n"
                "x :: List\nx = Nil\nmain :: IO ()\nmain = print (1 :: Int)\n",
                encoding="utf-8")
            proc = subprocess.run(
                [ghc, "-fno-code", "-i" + str(tmpdir),
                 str(tmpdir / "Main.hs")],
                cwd=tmp, capture_output=True, text=True, timeout=120)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("Ambiguous occurrence", proc.stderr)


if __name__ == "__main__":
    unittest.main()
