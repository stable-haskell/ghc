# SPDX-License-Identifier: Apache-2.0
"""NoFib 118-fix triad: non-linker W43 failures toward 118/118.

INV-QUAL-007 triad for the four fixed failure groups (the fifth,
``shootout/fannkuch-redux`` status 4, is a correctly fail-closed
finding — the program performs a genuine 1-byte heap overrun that
native GHC tolerates via zeroed allocator slack — and stays blocked):

* ``shootout/reverse-complement`` ``missing-input``: the campaign only
  generated ``boot.sh``/``fasta`` and ``*.stdin.template`` inputs, while
  the benchmark's Makefile builds its input with the C ``fasta-c``
  recipe. Fixed by generating the ``fasta-c`` input at the exact mode
  size (sandboxed, ``\\r``-stripped like the Makefile pipe) with a
  size-proportional ceiling.
* ``real/maillist`` SIGXCPU (``status=-24``): ``RLIMIT_CPU`` counts
  consumed CPU across all JVM threads while the budget was one wall
  second per wall second; the explicitly 4-wide JVM legitimately burns
  several CPU seconds per wall second, so healthy parallel runs died
  before the wall timeout. Fixed by scaling the JVM-side CPU budget
  with the configured processor width (wall timeout unchanged).
* ``real/ben-raytrace`` / ``real/smallpt`` / ``spectral/secretary``
  native-compile failures (``System.Random`` / ``Data.STRef.Unboxed``
  / ``System.Random.Stateful``): bare toolchain ships no such units.
  Fixed by staging pinned vendored Hackage sources with ``-i`` on both
  compilers (identical sources, byte-identical stdout) and stripping
  the unsatisfiable ``-package`` flags.
* Run output ceiling: fixed 64 MiB truncated genuine large echoed
  inputs (norm ``reverse-complement`` is ~510 MB); the ceiling now
  scales with the staged input.

Each group carries regression (exact W43 shape, fails before / passes
after), positive (valid boundary/real-corpus), and negative
(refusal/adversarial, fail-closed) coverage. Heavy legs are gated on
the real toolchain (``cc``, ``ghc``, ``sandbox-exec``, pinned store
tarballs) and stay hermetic (fixture trees under ``tmp_path``-style
temporary directories, no repo writes, no network).
"""
from __future__ import annotations

import io
import os
import re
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


def sandbox_available() -> bool:
    return (
        sys.platform == "darwin"
        and Path("/usr/bin/sandbox-exec").is_file()
    )


def cc_available() -> bool:
    return nofib._find_c_compiler() is not None


def ghc_available() -> bool:
    return shutil.which("ghc") is not None


def dep_tarballs_available() -> bool:
    return nofib._NOFIB_HACKAGE_TARBALLS.is_dir()


# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------

#: Minimal ``fasta-c`` stand-in: deterministic, exercises the Makefile
#: ``tr -d '\\r'`` pipe via CRLF line endings. ``argv[1]`` units each
#: emit two bases so sizes stay small in tests.
FIXTURE_FASTA_C = """\
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv) {
    long n = argc > 1 ? atol(argv[1]) : 0;
    if (n <= 0) return 1;
    for (long i = 0; i < 2 * n; i++) {
        putchar("ACGT"[i % 4]);
        if (i % 60 == 59) { putchar('\\r'); putchar('\\n'); }
    }
    if ((2 * n) % 60 != 0) { putchar('\\r'); putchar('\\n'); }
    return 0;
}
"""

#: ``reverse-complement``-shaped Makefile: the ``fasta-c`` INPUT_FILE
#: recipe with mode sizes (small on purpose: fixture generator scale).
FIXTURE_MAKEFILE = """\
PROG = revcomp
SRCS = Main.hs
FAST_OPTS = 10
NORM_OPTS = 20
SLOW_OPTS = 30
INPUT_FILE = reverse-complement.faststdin

reverse-complement.faststdin : fasta-c
\t./fasta-c $(FAST_OPTS) | tr -d '\\r' > reverse-complement.faststdin

fasta-c : ../fasta/fasta-c.c
\t$(CC) -std=gnu99 -O3 -fomit-frame-pointer ../fasta/fasta-c.c -o fasta-c
"""


def make_fasta_tree(base: Path, size_fast: str = "10") -> Path:
    """Fixture ``shootout`` layout: ``revcomp`` bench + ``fasta`` source."""
    fasta_dir = base / "fasta"
    fasta_dir.mkdir(parents=True, exist_ok=True)
    (fasta_dir / "fasta-c.c").write_text(FIXTURE_FASTA_C, encoding="utf-8")
    bench_dir = base / "revcomp"
    bench_dir.mkdir(parents=True, exist_ok=True)
    (bench_dir / "Main.hs").write_text(
        "module Main where\nmain :: IO ()\nmain = interact id\n",
        encoding="utf-8")
    (bench_dir / "Makefile").write_text(
        FIXTURE_MAKEFILE.replace("FAST_OPTS = 10",
                                 f"FAST_OPTS = {size_fast}"),
        encoding="utf-8")
    return bench_dir


def make_bench(directory: Path, name: str = "revcomp",
               category: str = "shootout",
               fast_opts: list[str] | None = None) -> "nofib.NofibBenchmark":
    make = {"fast_opts": list(fast_opts) if fast_opts is not None else ["10"],
            "norm_opts": None, "slow_opts": None, "prog_args": [],
            "srcs": None, "excluded_srcs": [], "hc_opts": [],
            "stdin_file": None,
            "text": (directory / "Makefile").read_text(encoding="utf-8")
            if (directory / "Makefile").is_file() else ""}
    return nofib.NofibBenchmark(
        category=category, name=name, directory=directory, make=make)


def make_plan(base: Path) -> dict:
    return {"base": base, "roots": [base], "hs_files": [base / "Main.hs"],
            "c_files": [], "data": [], "lhs_unlit": {}}


# ---------------------------------------------------------------------------
# Group A — reverse-complement ``missing-input`` (fasta-c recipe)
# ---------------------------------------------------------------------------

class FastaCRecipeTests(unittest.TestCase):
    """Regression: W43 ``missing-input:reverse-complement.stdin``."""

    def test_w43_shape_generates_exact_stdin(self) -> None:
        """Exact W43 shape (Makefile ``fasta-c`` INPUT_FILE recipe, stdin
        absent) stages a file instead of reporting missing-input."""
        if not (cc_available() and sandbox_available()):
            self.skipTest("needs cc + sandbox-exec")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench_dir = make_fasta_tree(tmpdir)
            bench = make_bench(bench_dir)
            stage = tmpdir / "stage"
            stage.mkdir()
            generated = nofib._generate_fasta_c_stdin(
                bench, "reverse-complement.faststdin", "fast",
                stage, tmpdir / "work", 120.0)
            self.assertIsNotNone(generated)
            assert generated is not None
            staged, size = generated
            self.assertEqual(size, 10)
            raw = staged.read_bytes()
            # Fixture emits 2 bases per unit, no CR survives the pipe.
            self.assertEqual(len(raw), 20 + 1)  # 20 bases + newline
            self.assertNotIn(b"\r", raw)
            self.assertTrue(raw.startswith(b"ACGTACGT"))

    def test_find_fasta_c_source_sibling(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench_dir = make_fasta_tree(tmpdir)
            bench = make_bench(bench_dir)
            found = nofib._find_fasta_c_source(bench)
            self.assertIsNotNone(found)
            assert found is not None
            self.assertEqual(found.name, "fasta-c.c")

    def test_find_fasta_c_source_missing_is_none(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench_dir = tmpdir / "lonely"
            bench_dir.mkdir()
            bench = make_bench(bench_dir)
            self.assertIsNone(nofib._find_fasta_c_source(bench))

    def test_ensure_generator_compiles_and_runs(self) -> None:
        if not cc_available():
            self.skipTest("needs cc")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench_dir = make_fasta_tree(tmpdir)
            binary = nofib._ensure_fasta_c_generator(
                bench_dir.parent / "fasta" / "fasta-c.c",
                tmpdir / "work", 120.0)
            self.assertIsNotNone(binary)
            assert binary is not None
            proc = subprocess.run(
                [str(binary), "3"], capture_output=True, timeout=60)
            self.assertEqual(proc.returncode, 0)
            self.assertEqual(proc.stdout, b"ACGTAC\r\n")

    def test_generate_without_compiler_is_missing_input(self) -> None:
        """No C compiler: fail closed (missing-input), never half-staged."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench_dir = make_fasta_tree(tmpdir)
            bench = make_bench(bench_dir)
            stage = tmpdir / "stage"
            stage.mkdir()
            with mock.patch.object(
                    nofib, "_find_c_compiler", return_value=None):
                self.assertIsNone(nofib._generate_fasta_c_stdin(
                    bench, "reverse-complement.faststdin", "fast",
                    stage, tmpdir / "work", 120.0))
            self.assertFalse((stage / "reverse-complement.faststdin").exists())

    def test_generate_without_source_is_missing_input(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            (tmpdir / "fasta").mkdir()
            bench_dir = tmpdir / "revcomp"
            bench_dir.mkdir()
            (bench_dir / "Makefile").write_text(
                FIXTURE_MAKEFILE, encoding="utf-8")
            bench = make_bench(bench_dir)
            stage = tmpdir / "stage"
            stage.mkdir()
            self.assertIsNone(nofib._generate_fasta_c_stdin(
                bench, "reverse-complement.faststdin", "fast",
                stage, tmpdir / "work", 120.0))

    def test_generate_rejects_non_integer_size(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench_dir = make_fasta_tree(tmpdir)
            bench = make_bench(bench_dir, fast_opts=["not-a-number"])
            stage = tmpdir / "stage"
            stage.mkdir()
            self.assertIsNone(nofib._generate_fasta_c_stdin(
                bench, "reverse-complement.faststdin", "fast",
                stage, tmpdir / "work", 120.0))

    def test_generate_rejects_zero_size(self) -> None:
        """Fixture generator exits nonzero on non-positive size."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench_dir = make_fasta_tree(tmpdir)
            bench = make_bench(bench_dir, fast_opts=["0"])
            stage = tmpdir / "stage"
            stage.mkdir()
            if not (cc_available() and sandbox_available()):
                self.skipTest("needs cc + sandbox-exec")
            self.assertIsNone(nofib._generate_fasta_c_stdin(
                bench, "reverse-complement.faststdin", "fast",
                stage, tmpdir / "work", 120.0))

    def test_generate_uses_norm_size_at_norm_speed(self) -> None:
        """Mode sizes are exact: norm uses NORM_OPTS, not FAST_OPTS."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench_dir = make_fasta_tree(tmpdir)
            (bench_dir / "Makefile").write_text(
                "PROG = revcomp\nSRCS = Main.hs\n"
                "FAST_OPTS = 10\nNORM_OPTS = 25\nSLOW_OPTS = 30\n"
                "INPUT_FILE = reverse-complement.stdin\n"
                "reverse-complement.stdin : fasta-c\n"
                "\t./fasta-c $(NORM_OPTS) | tr -d '\\r' > reverse-complement.stdin\n",
                encoding="utf-8")
            bench = make_bench(bench_dir)
            bench.make["norm_opts"] = ["25"]
            stage = tmpdir / "stage"
            stage.mkdir()
            if not (cc_available() and sandbox_available()):
                self.skipTest("needs cc + sandbox-exec")
            generated = nofib._generate_fasta_c_stdin(
                bench, "reverse-complement.stdin", "norm",
                stage, tmpdir / "work", 120.0)
            self.assertIsNotNone(generated)
            assert generated is not None
            staged, size = generated
            self.assertEqual(size, 25)
            self.assertEqual(len(staged.read_bytes()), 50 + 1)


# ---------------------------------------------------------------------------
# Group B — maillist SIGXCPU (JVM CPU-budget scaling)
# ---------------------------------------------------------------------------

class JvmCpuBudgetTests(unittest.TestCase):
    """Regression: W43 ``jvm-run-failed:fork=0:status=-24`` (SIGXCPU).

    ``RLIMIT_CPU`` counts consumed CPU seconds across every JVM thread
    while the budget equalled one wall second per wall second; the
    explicitly multi-threaded JVM (parallel GC, C2, application)
    legitimately burns several CPU seconds per wall second, so healthy
    parallel runs died before the wall-clock timeout fired.
    """

    def test_w43_shape_scaled(self) -> None:
        """Exact W43 budget (120 s wall) now allows 4-wide CPU burn."""
        self.assertEqual(nofib.jvm_cpu_seconds(120), 480)
        self.assertEqual(nofib.jvm_cpu_seconds(120.0), 480)

    def test_scales_with_configured_width(self) -> None:
        self.assertEqual(nofib.JVM_ACTIVE_PROCESSORS, 4)
        self.assertEqual(nofib.jvm_cpu_seconds(30), 120)
        self.assertEqual(nofib.jvm_cpu_seconds(60), 240)
        self.assertEqual(nofib.jvm_cpu_seconds(1), 4)
        flags = nofib.jvm_ergonomics_flags([])
        self.assertIn(
            f"-XX:ActiveProcessorCount={nofib.JVM_ACTIVE_PROCESSORS}",
            flags)

    def test_never_zero(self) -> None:
        """A zero CPU budget would SIGXCPU instantly; floor at one width."""
        self.assertEqual(nofib.jvm_cpu_seconds(0), 4)
        self.assertEqual(nofib.jvm_cpu_seconds(0.5), 4)
        self.assertEqual(nofib.jvm_cpu_seconds(-3), 4)

    def test_wiring_jvm_scaled_native_unscaled(self) -> None:
        """Lock the wiring: every JVM launch scales, every native one
        keeps the unscaled single-capability budget.

        Source-level by design: the helper existing is not the fix —
        all six run sites must call the right variant. If a future
        launch is added, this test forces an explicit scaling decision
        instead of silently inheriting the old SIGXCPU shape.
        """
        source = (ROOT / "scripts" / "run_nofib.py").read_text(
            encoding="utf-8")
        self.assertEqual(
            source.count("cpu_seconds=jvm_cpu_seconds(run_timeout)"), 3,
            "three JVM launches (warmup, timed forks, canary) must scale")
        self.assertEqual(
            source.count("cpu_seconds=int(run_timeout)"), 3,
            "three native launches (warmup, timed forks, canary) stay 1:1")


# ---------------------------------------------------------------------------
# Group D — workload-proportional output ceiling
# ---------------------------------------------------------------------------

class RunOutputCapTests(unittest.TestCase):
    """Regression: fixed 64 MiB truncated genuine large echoed inputs
    (norm ``reverse-complement`` echoes ~510 MB)."""

    def test_w43_shape_scaled(self) -> None:
        """Exact W43 workload (510 MB staged stdin) fits with headroom.

        Formula check without writing 510 MB: the real staged size
        comes from the filesystem; only the arithmetic is mocked.
        """
        with tempfile.TemporaryDirectory() as tmp:
            staged = Path(tmp) / "reverse-complement.stdin"
            staged.write_bytes(b"x")
            with mock.patch.object(
                    Path, "stat",
                    return_value=mock.Mock(st_size=510 * 1024 * 1024)):
                self.assertEqual(
                    nofib.run_output_cap(staged), 2 * 510 * 1024 * 1024)

    def test_small_inputs_keep_default(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            staged = Path(tmp) / "small.stdin"
            staged.write_bytes(b"x" * (10 * 1024 * 1024))
            self.assertEqual(nofib.run_output_cap(staged),
                             nofib.NOFIB_OUTPUT_CAP)
            staged.write_bytes(b"x" * (32 * 1024 * 1024))
            self.assertEqual(nofib.run_output_cap(staged),
                             nofib.NOFIB_OUTPUT_CAP)
            staged.write_bytes(b"x" * (40 * 1024 * 1024))
            self.assertEqual(nofib.run_output_cap(staged),
                             2 * 40 * 1024 * 1024)

    def test_none_and_missing_are_default(self) -> None:
        self.assertEqual(nofib.run_output_cap(None), nofib.NOFIB_OUTPUT_CAP)
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(
                nofib.run_output_cap(Path(tmp) / "absent.stdin"),
                nofib.NOFIB_OUTPUT_CAP)

    def test_wiring_all_launches_capped(self) -> None:
        """All six run sites pass the workload cap (warmup/timed/canary,
        native/JVM); a future launch without ``cap=`` fails loudly."""
        source = (ROOT / "scripts" / "run_nofib.py").read_text(
            encoding="utf-8")
        self.assertEqual(source.count("cap=output_cap"), 6)


# ---------------------------------------------------------------------------
# Group C — ben-raytrace / smallpt / secretary missing units
# ---------------------------------------------------------------------------

#: Key module per vendored tarball (regression: the pin must contain the
#: module the benchmark imports, not just any same-named tarball).
DEP_KEY_MODULES = {
    "random-1.1": "System/Random.hs",
    "random-1.3.1": "src/System/Random.hs",
    "splitmix-0.1.3.2": "src/System/Random/SplitMix.hs",
    "parallel-3.2.2.0": "Control/Parallel.hs",
    "primitive-0.9.1.0": "Data/Primitive/Types.hs",
    "unboxed-ref-0.4.0.0": "Data/STRef/Unboxed.hs",
}

#: Extra files that must ship inside the vendored trees.
DEP_KEY_EXTRA = {
    "primitive-0.9.1.0": ["cbits/primitive-memops.c"],
}


class DepMappingTests(unittest.TestCase):
    """Regression: the exact W43 per-benchmark dependency shapes."""

    def test_secretary_needs_random_1_1(self) -> None:
        # The golden records the pre-1.2 StdGen stream: only 1.1
        # reproduces it on both sides.
        self.assertEqual(
            nofib.nofib_deps_for("spectral/secretary"), ["random-1.1"])

    def test_smallpt_needs_unboxed_ref_stack(self) -> None:
        self.assertEqual(
            nofib.nofib_deps_for("real/smallpt"),
            ["unboxed-ref-0.4.0.0", "primitive-0.9.1.0"])

    def test_ben_raytrace_needs_random_1_3_stack(self) -> None:
        # NoFib (9.14.1 era and current) implements ``uniformByteArrayM``,
        # a ``StatefulGen`` method only ``random-1.3+`` declares: the 1.2
        # pin can never satisfy the benchmark (native
        # ``GHC-54721`` missing-method failure before, staged
        # 1.3.1 compiles after).
        self.assertEqual(
            nofib.nofib_deps_for("real/ben-raytrace"),
            ["random-1.3.1", "splitmix-0.1.3.2", "parallel-3.2.2.0",
             "primitive-0.9.1.0"])

    def test_bare_name_fallback(self) -> None:
        # Uniform ``_bench_entry`` fallback (see
        # ``test_nofib_remaining_triad.BenchEntryFallbackTests``): a bare
        # id resolves its unique ``"<category>/<name>"`` entry, so bare
        # ids stage the same deps as the full ids the campaign passes.
        self.assertEqual(nofib.nofib_deps_for("secretary"), ["random-1.1"])
        self.assertEqual(
            nofib.nofib_deps_for("smallpt"),
            ["unboxed-ref-0.4.0.0", "primitive-0.9.1.0"])

    def test_unknown_benchmark_stages_nothing(self) -> None:
        self.assertEqual(nofib.nofib_deps_for("imaginary/foo"), [])
        self.assertEqual(nofib.nofib_deps_for("real/eff"), [])


class StripDepPackagesTests(unittest.TestCase):
    """Regression: W43 ``native-compile-failed`` came from the Makefile
    ``-package`` flags naming units the bare toolchain does not ship."""

    def test_secretary_shape(self) -> None:
        self.assertEqual(
            nofib.strip_dep_packages(["-package", "random"], ["random"]),
            [])

    def test_attached_form(self) -> None:
        self.assertEqual(
            nofib.strip_dep_packages(["-package=random"], ["random"]), [])

    def test_unstaged_units_kept_verbatim(self) -> None:
        self.assertEqual(
            nofib.strip_dep_packages(["-package", "base"], ["random"]),
            ["-package", "base"])
        self.assertEqual(
            nofib.strip_dep_packages(
                ["-package-id", "base-4.22.0.0-abc123"], ["random"]),
            ["-package-id", "base-4.22.0.0-abc123"])

    def test_mixed_flags(self) -> None:
        self.assertEqual(
            nofib.strip_dep_packages(
                ["-O2", "-package", "random", "-package", "base",
                 "-package=parallel", "-package-id", "x-1-y"],
                ["random", "parallel"]),
            ["-O2", "-package", "base", "-package-id", "x-1-y"])

    def test_empty_units_is_identity(self) -> None:
        flags = ["-package", "random", "-O1"]
        self.assertEqual(nofib.strip_dep_packages(flags, []), flags)
        self.assertEqual(nofib.strip_dep_packages([], ["random"]), [])

    def test_trailing_flag_kept(self) -> None:
        # Degenerate input must not loop or drop: trailing `-package`
        # with no unit passes through untouched.
        self.assertEqual(
            nofib.strip_dep_packages(["-package"], ["random"]),
            ["-package"])


@unittest.skipUnless(dep_tarballs_available(),
                     "needs pinned nofib dep tarballs in the Nix store")
class DepTarballTests(unittest.TestCase):
    """Positive: the pinned Nix tarballs contain the imported modules."""

    def test_all_six_tarballs_present(self) -> None:
        for dep, meta in nofib._NOFIB_DEP_SOURCES.items():
            archive = nofib._NOFIB_HACKAGE_TARBALLS / meta["tarball"]
            self.assertTrue(archive.is_file(), f"missing: {meta['tarball']}")

    def test_key_modules_inside(self) -> None:
        for dep, key in DEP_KEY_MODULES.items():
            meta = nofib._NOFIB_DEP_SOURCES[dep]
            archive = nofib._NOFIB_HACKAGE_TARBALLS / meta["tarball"]
            with tarfile.open(archive, "r:gz") as tar:
                names = tar.getnames()
            self.assertTrue(
                any(n.endswith("/" + key) or n == key for n in names),
                f"{dep} lacks {key}")
            for extra in DEP_KEY_EXTRA.get(dep, []):
                self.assertTrue(
                    any(n.endswith("/" + extra) for n in names),
                    f"{dep} lacks {extra}")

    def test_single_top_directory(self) -> None:
        for dep, meta in nofib._NOFIB_DEP_SOURCES.items():
            archive = nofib._NOFIB_HACKAGE_TARBALLS / meta["tarball"]
            with tarfile.open(archive, "r:gz") as tar:
                tops = {n.split("/", 1)[0] for n in tar.getnames()
                        if "/" in n}
            self.assertEqual(len(tops), 1, f"{dep}: {sorted(tops)}")

    def test_hs_subdirs_exist(self) -> None:
        for dep, meta in nofib._NOFIB_DEP_SOURCES.items():
            with tempfile.TemporaryDirectory() as tmp:
                root = nofib._extract_dep_tarball(dep, Path(tmp) / dep)
                self.assertIsNotNone(root, dep)
                assert root is not None
                hs_root = root / meta["hs_subdir"] if meta["hs_subdir"] \
                    else root
                self.assertTrue(hs_root.is_dir(), f"{dep}: {hs_root}")
                for c_rel in meta["c_sources"]:
                    self.assertTrue(
                        (root / c_rel).is_file(), f"{dep}: {c_rel}")


@unittest.skipUnless(dep_tarballs_available(),
                     "needs pinned nofib dep tarballs in the Nix store")
class DepStagingTests(unittest.TestCase):
    """Positive: staging wires identical sources into the compile plan."""

    def stage(self, tmp: str, bench_id: str):
        base = Path(tmp) / "stage"
        base.mkdir(parents=True, exist_ok=True)
        plan = make_plan(base)
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc)
        assert ghc is not None
        staged = nofib.stage_nofib_deps(bench_id, plan, ghc, 300.0)
        return plan, staged

    def test_secretary_staging(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            plan, staged = self.stage(tmp, "spectral/secretary")
            self.assertEqual(staged["units"], ["random"])
            self.assertTrue(
                any((Path(r) / "System" / "Random.hs").is_file()
                    for r in staged["roots"]))
            self.assertTrue(
                all(str(r).startswith(str(plan["base"]))
                    for r in staged["roots"]))
            self.assertEqual(staged["objects"], [])
            self.assertIsNone(staged["note"])

    def test_smallpt_staging_precompiles_c(self) -> None:
        if shutil.which("ghc") is None:
            self.skipTest("needs ghc")
        with tempfile.TemporaryDirectory() as tmp:
            plan, staged = self.stage(tmp, "real/smallpt")
            self.assertEqual(sorted(staged["units"]),
                             ["primitive", "unboxed-ref"])
            self.assertEqual(len(staged["objects"]), 1)
            self.assertTrue(staged["objects"][0].suffix == ".o")
            self.assertIn(staged["objects"][0], plan["c_files"])
            self.assertTrue(all(
                (Path(r)).is_dir() for r in staged["roots"]))

    def test_staged_needs_xcpp(self) -> None:
        # primitive/parallel/random-1.2 sources carry CPP directives, so
        # both compilers must pass -XCPP when deps are staged.
        with tempfile.TemporaryDirectory() as tmp:
            _, staged = self.stage(tmp, "real/ben-raytrace")
            self.assertTrue(staged["needs_xcpp"])

    def test_native_end_to_end_random_1_1(self) -> None:
        """The staged ``random-1.1`` compiles and runs natively with the
        exact pre-1.2 stream (``[77,38,44]``) — the byte-identity the
        campaign needs on both sides for the golden to agree."""
        if shutil.which("ghc") is None:
            self.skipTest("needs ghc")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            plan, staged = self.stage(tmp, "spectral/secretary")
            main = tmpdir / "Fixture11.hs"
            main.write_text(
                "import System.Random (mkStdGen, randomRs)\n"
                "main :: IO ()\n"
                "main = print (take 3 (randomRs (0, 100) "
                "(mkStdGen 42) :: [Int]))\n",
                encoding="utf-8")
            out = tmpdir / "fixture11"
            argv = (["ghc", "-O0", "-XCPP"]
                    + [f"-i{root}" for root in staged["roots"]]
                    + [str(main), "-o", str(out)])
            proc = subprocess.run(argv, capture_output=True, timeout=300,
                                  cwd=tmpdir)
            self.assertEqual(proc.returncode, 0, proc.stderr.decode(
                "utf-8", "replace")[-2000:])
            run = subprocess.run([str(out)], capture_output=True,
                                 timeout=120)
            self.assertEqual(run.returncode, 0)
            self.assertEqual(run.stdout.strip().splitlines()[-1],
                             b"[77,38,44]")

    def test_min_version_refs_satisfied(self) -> None:
        """Self-check: every ``MIN_VERSION_pkg(a,b,c)`` in the staged
        sources must resolve to an installed boot package at or above
        the required version — otherwise the toolchain-predefined
        macros could select stale branches. Fails loudly instead of
        miscompiling when a future dep raises a requirement."""
        from subprocess import run as _run
        ghc = shutil.which("ghc")
        if ghc is None:
            self.skipTest("needs ghc")
        db = _run([ghc, "--print-global-package-db"], capture_output=True,
                  timeout=60, text=True)
        self.assertEqual(db.returncode, 0)
        installed: dict[str, tuple[int, ...]] = {}
        for conf in Path(db.stdout.strip()).glob("*.conf"):
            text = conf.read_text(encoding="utf-8", errors="replace")
            name_m = re.search(r"^name:\s*(\S+)\s*$", text, re.M)
            ver_m = re.search(r"^version:\s*(\S+)\s*$", text, re.M)
            if name_m and ver_m:
                nums = tuple(int(x) for x in re.split(r"[.\-]", ver_m.group(1))
                             if x.isdigit())
                name = name_m.group(1)
                if name not in installed or nums > installed[name]:
                    installed[name] = nums
        staged_units = set()
        for dep, meta in nofib._NOFIB_DEP_SOURCES.items():
            staged_units.update(meta["units"])
        with tempfile.TemporaryDirectory() as tmp:
            refs: set[tuple[str, tuple[int, ...]]] = set()
            for dep in ("random-1.3.1", "splitmix-0.1.3.2",
                        "parallel-3.2.2.0", "primitive-0.9.1.0"):
                meta = nofib._NOFIB_DEP_SOURCES[dep]
                root = nofib._extract_dep_tarball(dep, Path(tmp) / dep)
                assert root is not None
                hs_root = root / meta["hs_subdir"] if meta["hs_subdir"] \
                    else root
                for hs in (*hs_root.rglob("*.hs"),):
                    text = hs.read_text(encoding="utf-8", errors="replace")
                    for m in re.finditer(
                            r"MIN_VERSION_([A-Za-z0-9_]+)"
                            r"\(\s*([0-9]+)\s*,\s*([0-9]+)\s*,"
                            r"\s*([0-9]+)\s*\)", text):
                        refs.add((m.group(1),
                                  (int(m.group(2)), int(m.group(3)),
                                   int(m.group(4)))))
            self.assertTrue(refs, "expected MIN_VERSION refs in dep trees")
            for macro_pkg, need in sorted(refs):
                # Cabal spells the macro with underscores
                # (MIN_VERSION_template_haskell) for the dashed unit
                # (template-haskell): normalize before lookup.
                for cand in (macro_pkg, macro_pkg.replace("_", "-")):
                    if cand in installed:
                        pkg = cand
                        break
                else:
                    pkg = macro_pkg
                self.assertNotIn(
                    pkg, staged_units,
                    f"MIN_VERSION_{macro_pkg} refers to a staged unit: pin "
                    "the macro explicitly instead of comparing against an "
                    "uninstalled package")
                self.assertIn(pkg, installed, f"needs installed {pkg}")
                have = installed[pkg] + (0,) * (3 - len(installed[pkg]))
                self.assertGreaterEqual(
                    have[:3], need,
                    f"installed {pkg}-{installed[pkg]} below "
                    f"MIN_VERSION_{macro_pkg}{need}")


class DepStagingNegativeTests(unittest.TestCase):
    """Negative: staging fails closed, never half-wired."""

    def test_missing_tarballs_stage_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            base = tmpdir / "stage"
            base.mkdir()
            plan = make_plan(base)
            with mock.patch.object(
                    nofib, "_NOFIB_HACKAGE_TARBALLS", tmpdir / "absent"):
                staged = nofib.stage_nofib_deps(
                    "spectral/secretary", plan, "ghc", 60.0)
            self.assertEqual(staged["roots"], [])
            self.assertEqual(staged["objects"], [])
            self.assertEqual(staged["units"], [])
            self.assertIsNotNone(staged["note"])
            # The plan is untouched: the compile proceeds exactly as
            # before (original missing-module verdict, no stray flags).
            self.assertEqual(plan["roots"], [base])
            self.assertEqual(plan["c_files"], [])

    def test_unknown_dep_extract_is_none(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            self.assertIsNone(
                nofib._extract_dep_tarball("no-such-dep", Path(tmp)))

    def test_traversal_member_refused(self) -> None:
        # ``a/../../evil`` must not pass a mere prefix check: the whole
        # archive is refused (no single top dir survives the allowlist).
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            archive = tmpdir / "evil.tar.gz"
            with tarfile.open(archive, "w:gz") as tar:
                for name in ("pkg/M.hs", "pkg/../../evil.hs"):
                    data = b"x"
                    info = tarfile.TarInfo(name)
                    info.size = len(data)
                    tar.addfile(info, io.BytesIO(data))
            with mock.patch.dict(
                    nofib._NOFIB_DEP_SOURCES,
                    {"evil": {"tarball": "evil.tar.gz", "hs_subdir": "",
                               "c_sources": [], "units": ["evil"]}}):
                (tmpdir / "store").mkdir()
                shutil.copy(archive, tmpdir / "store" / "evil.tar.gz")
                with mock.patch.object(
                        nofib, "_NOFIB_HACKAGE_TARBALLS",
                        tmpdir / "store"):
                    self.assertIsNone(
                        nofib._extract_dep_tarball("evil", tmpdir / "out"))

    def test_multi_top_tarball_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            archive = tmpdir / "multi.tar.gz"
            with tarfile.open(archive, "w:gz") as tar:
                for top in ("aaa", "bbb"):
                    data = b"x"
                    info = tarfile.TarInfo(f"{top}/M.hs")
                    info.size = len(data)
                    tar.addfile(info, io.BytesIO(data))
            with mock.patch.dict(
                    nofib._NOFIB_DEP_SOURCES,
                    {"multi": {"tarball": "multi.tar.gz", "hs_subdir": "",
                               "c_sources": [], "units": ["multi"]}}):
                dest = tmpdir / "out"
                dest.mkdir()
                (tmpdir / "store").mkdir()
                shutil.copy(archive, tmpdir / "store" / "multi.tar.gz")
                with mock.patch.object(
                        nofib, "_NOFIB_HACKAGE_TARBALLS",
                        tmpdir / "store"):
                    self.assertIsNone(
                        nofib._extract_dep_tarball("multi", dest))

    def test_dep_c_compile_failure_is_noted(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            base = tmpdir / "stage"
            base.mkdir()
            plan = make_plan(base)
            with mock.patch.object(
                    nofib, "_compile_dep_c", return_value=False):
                if not dep_tarballs_available():
                    self.skipTest("needs pinned dep tarballs")
                staged = nofib.stage_nofib_deps(
                    "real/smallpt", plan, "ghc", 60.0)
            self.assertEqual(staged["objects"], [])
            self.assertIsNotNone(staged["note"])
            self.assertIn("C compile failed", staged["note"])
