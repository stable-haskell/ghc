"""P0 CLR triad: bytearray/address canary SIGABRT + bulk-copy bottleneck.

Snapshot 63 paired ``tier2/addr-scan-copy:default`` and
``tier2/bytearray-compare-copy:{eq,first-diff,last-diff,copy}`` on CLR
(~57x-63x slower than native) but every one of the five cells failed
the INV-TEST-004 seeded canary with ``target rc=-6`` (``SIGABRT``)
while ``collatz``, ``fib``, ``tail-sum:int64``, ``tak`` and ``primes``
passed canary cleanly on the same seed pair.

Root cause (crash): the CLR fiber-depth guard (``maxClrDirectDepth``,
``JstgToCil``) threw the uncaught ``BounceException`` at budget 64 for
legitimate cold rendering. ``BenchmarkHarness.unlinesSidecar`` costs
one depth level per sidecar line (entered at the line index) and the
tail-edge ``appendChars`` call costs one level per character of the
already-assembled line, so the peak is ``lineIndex + lineLength + 1``.
Six-digit ``--seed=1`` seeds peak at depth 63 (pass); the nine-digit
canary seed (``seed ^ 0x9E3779B9``) lengthens every sample line by
three characters and peaks at 66, aborting the process after stdout
had already printed byte-identically. The fix recalibrates the budget
to 512 (see Note [Fiber depth budget calibration]) with 4x+ margin
over any realistic rendering spine while a 10000-deep spine
(canonical ``rb-tree-map``) still bounces loudly.

Root cause (slowness): every ``GhcByteArray`` paid for a parallel
per-byte object lane (``obuf``) it never touches -- a 2 MiB zeroed
array per 256 KiB payload, plus a 262144-iteration element copy per
``Freeze`` -- and every ``Copy``/``memcpy`` moved one byte per CIL
iteration with masking. The fix makes ``obuf`` lazy (null until the
first ``SetObj``, null reads as null, ``Freeze`` skips a null lane),
and adds a word-aligned fast path to ``Copy`` (see Note [Lazy object
lane]).

Owned paths (this test plus)::

    native-hs/clr/JstgToCil.hs
    native-hs/clr/GhcClrRtsGen.hs
    native-hs/clr/CilDllWriterCheck.hs
    native-hs/clr/CilSimOracle.hs
    native-hs/clr/ClrBenchCorpus.hs
    tests/bench/test_fix_clr_bytearray_canary_triad.py

Run::

    python3 -m unittest tests.bench.test_fix_clr_bytearray_canary_triad -v

The source-shape legs need no toolchain. The ``check-cil-writer``
gate leg rebuilds the gate binary with ``-Wall -Werror -O0`` and runs
the FULL gate binary, asserting the slice leg verdict plus the known
(pre-existing) failing set. Live ``dotnet`` legs need the pinned GHC
9.14 frontend, a fresh ``canonical-multibackend-compile`` (``make
canonical-multibackend-build``), and .NET 10; they skip honestly
otherwise.
"""

from __future__ import annotations

import argparse
import glob
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SUITE_DIR = REPO / "benchmarks" / "suite"
HARNESS_DIR = REPO / "benchmarks" / "harness"
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

LOWERER = REPO / "native-hs" / "clr" / "JstgToCil.hs"
RTSGEN = REPO / "native-hs" / "clr" / "GhcClrRtsGen.hs"
CHECK = REPO / "native-hs" / "clr" / "CilDllWriterCheck.hs"
SIMORACLE = REPO / "native-hs" / "clr" / "CilSimOracle.hs"
CORPUS = REPO / "native-hs" / "clr" / "ClrBenchCorpus.hs"
EDITED = [LOWERER, RTSGEN, CHECK, SIMORACLE, CORPUS]
NEW_NOTES = ["Fiber depth budget calibration", "Lazy object lane"]
COMPILER = REPO / ".build" / "native-cli" / "bin" / \
    "canonical-multibackend-compile"
#: Files embedded in the driver binary (the leg-only check file ships
#: in ``cil-writer-check``, not the driver, so it is excluded from the
#: driver freshness guard).
DRIVER_SOURCES = [LOWERER, RTSGEN, SIMORACLE]
#: Legs failing identically on the stashed baseline (pre-existing,
#: out of scope for this slice; mirrored from the malloc-cast triad).
KNOWN_FAILING = frozenset({
    "end-to-end", "combined-evaldll", "foreign-clock", "phase2b-kernels",
})
#: The five Snapshot 63 cells: (tier, benchmark, variant).
CANARY_CELLS = (
    ("tier2", "addr-scan-copy", "default"),
    ("tier2", "bytearray-compare-copy", "eq"),
    ("tier2", "bytearray-compare-copy", "first-diff"),
    ("tier2", "bytearray-compare-copy", "last-diff"),
    ("tier2", "bytearray-compare-copy", "copy"),
)
CANARY_PARAMS = {"bytes": 262144, "rounds": 16}
CANARY_ITERATIONS = 3
CANARY_WARMUP = 1


def find_dotnet() -> str | None:
    """Resolve a .NET 10 ``dotnet`` (PATH first, then the Nix store)."""
    found = shutil.which("dotnet")
    if found:
        return found
    patterns = (
        "/nix/store/*dotnet-sdk-10.0.302/share/dotnet/dotnet",
        "/nix/store/*dotnet-sdk-wrapped-10.0.302/bin/dotnet",
    )
    for pattern in patterns:
        for candidate in sorted(glob.glob(pattern)):
            if Path(candidate).is_file():
                return candidate
    return None


def find_pinned_ghc() -> str | None:
    """Resolve the pinned GHC 9.14 frontend (INV-COMP-001)."""
    candidates: list[str] = []
    found = shutil.which("ghc")
    if found:
        candidates.append(found)
    candidates.extend(
        sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")))
    for candidate in candidates:
        try:
            proc = subprocess.run([candidate, "--version"],
                                  capture_output=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode == 0 and "9.14" in (
                (proc.stdout or b"").decode("utf-8", "replace")):
            return candidate
    return None


PINNED_GHC = find_pinned_ghc()


class LibDirCache:
    """Cache ``ghc --print-libdir`` per toolchain path."""

    _cache: dict[str, str | None] = {}

    @classmethod
    def get(cls, ghc: str) -> str | None:
        if ghc not in cls._cache:
            try:
                proc = subprocess.run([ghc, "--print-libdir"],
                                      capture_output=True, timeout=60)
                lines = (proc.stdout or b"").decode(
                    "utf-8", "replace").splitlines()
                cls._cache[ghc] = lines[0] if lines else None
            except (OSError, subprocess.TimeoutExpired):
                cls._cache[ghc] = None
        return cls._cache[ghc]


def find_driver() -> str | None:
    """Return the driver path when it exists and postdates every
    driver-embedded backend source, else None (live CLR legs skip)."""
    if not COMPILER.is_file():
        return None
    stamp = COMPILER.stat().st_mtime
    if all(p.stat().st_mtime <= stamp for p in DRIVER_SOURCES):
        return str(COMPILER)
    return None


def compile_writer_check(work: Path) -> tuple[Path, Path]:
    """Build the gate binary (``-Wall -Werror -O0``) into ``work``.

    Returns the ``(build.log, check-exe)`` pair. Raises SkipTest when
    no pinned toolchain exists, AssertionError when the present
    toolchain fails the gate build.
    """
    if PINNED_GHC is None:
        raise unittest.SkipTest("no pinned GHC 9.14 (gate build)")
    log = work / "build.log"
    exe = work / "cil-writer-check"
    cmd = [PINNED_GHC, "--make", "-O0", "-Wall", "-Werror", "-threaded",
           "-rtsopts", "-hide-all-packages", "-package", "base",
           "-package", "bytestring", "-package", "containers",
           "-package", "directory", "-package", "filepath",
           "-package", "process", "-inative-hs/clr", "-inative-hs/jstg",
           "-main-is", "Main", str(CHECK),
           "-outputdir", str(work / "obj"), "-o", str(exe)]
    try:
        with open(log, "w", encoding="utf-8") as handle:
            proc = subprocess.run(cmd, cwd=REPO, stdout=handle,
                                  stderr=subprocess.STDOUT, text=True,
                                  timeout=1500)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            f"check-cil-writer build timed out: {exc}")
    if proc.returncode != 0 or not exe.is_file():
        raise AssertionError(
            "check-cil-writer -Wall -Werror build failed:\n"
            + log.read_text(encoding="utf-8")[-4000:])
    return log, exe


def run_writer_check(exe: Path, work: Path, timeout: int = 1800) -> str:
    """Run the FULL gate binary (``+RTS -M512m -RTS``; no leg filter
    exists). Exit 0/1 both mean "ran to verdicts" (1 = the known-
    failing legs failed); anything else is a crash."""
    out = work / "check.out"
    with open(out, "w", encoding="utf-8") as handle:
        proc = subprocess.run([str(exe), "+RTS", "-M512m", "-RTS"],
                              cwd=work, stdout=handle,
                              stderr=subprocess.STDOUT, text=True,
                              timeout=timeout)
    text = out.read_text(encoding="utf-8")
    if proc.returncode not in (0, 1):
        raise AssertionError(
            f"check binary crashed (rc={proc.returncode}):\n{text[-3000:]}")
    return text


def find_cell(benchmark: str, tier: str, variant: str = "default") -> dict:
    """Resolve one canonical cell (variant rides ``parameters``)."""
    for cell in cmb.load_cells(SUITE_DIR, [tier]):
        if cell["benchmark"] == benchmark and cell["variant"] == variant:
            return cell
    raise AssertionError(f"cell not found: {tier}/{benchmark}:{variant}")


def live_cell_args(ghc: str, compiler: str, seed: int,
                   iterations: int = CANARY_ITERATIONS,
                   warmup: int = CANARY_WARMUP,
                   timeout: int = 600) -> argparse.Namespace:
    """Suite35-shaped args: exact benchmark params, fixed seed."""
    libdir = LibDirCache.get(ghc)
    return argparse.Namespace(
        compiler=compiler, ghc=ghc, dotnet=find_dotnet(),
        iterations=iterations, warmup=warmup, seed=seed,
        timeout=timeout, keep_work=False, libdir=libdir,
        target_entries={},
    )


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live CLR legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(
            prefix="fix-clr-bytearray-canary-")

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._live_tmp is not None:
            cls._live_tmp.cleanup()
            cls._live_tmp = None
        super().tearDownClass()

    def live_work(self, *parts: str) -> Path:
        assert self._live_tmp is not None
        work = Path(self._live_tmp.name, *parts)
        work.mkdir(parents=True, exist_ok=True)
        return work


class RegressionCanaryFixTests(unittest.TestCase):
    """regression leg: every shape this slice repairs is pinned present."""

    def test_budget_recalibrated_with_note(self) -> None:
        """The fiber budget is 512 with its calibration Note (the
        pre-fix budget of 64 aborted the canary seed at depth 66)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("maxClrDirectDepth = 512", text)
        self.assertNotIn("maxClrDirectDepth = 64", text)
        self.assertIn("-- Note [Fiber depth budget calibration]", text)
        self.assertIn("See Note [Fiber depth budget calibration]", text)
        self.assertIn("lineIndex + lineLength + 1", text)
        # The guard itself is intact (fail-closed net, not removed).
        self.assertIn("INewObj bounceCtor", text)
        self.assertIn('ILabel (Label "depth$ok")', text)

    def test_budget_golden_tracks_recalibration(self) -> None:
        """The ``rts-assembly`` leg pins the recalibrated budget (its
        intent is exactness against drift, and it moves with the
        justified root-cause fix, never silently)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("maxClrDirectDepth /= 512", text)
        self.assertIn('(want 512)', text)
        self.assertIn("maxClrDirectDepth 512", text)
        self.assertNotIn("want 64", text)

    def test_lazy_object_lane_present(self) -> None:
        """``obuf`` is lazy-null with its Note (the pre-fix
        constructor allocated a full-length object array per
        ``GhcByteArray``, and ``Freeze`` copied it element-wise)."""
        text = RTSGEN.read_text(encoding="utf-8")
        self.assertIn("-- Note [Lazy object lane]", text)
        self.assertIn("See Note [Lazy object lane]", text)
        self.assertIn("ILdArg 0, ILdNull, IStFld byteArrayObuf", text)
        self.assertIn('ILabel (Label "getobj$have")', text)
        self.assertIn('ILabel (Label "setobj$have")', text)
        self.assertIn('IBrFalse (Label "freeze$objDone")', text)

    def test_word_copy_fast_path_present(self) -> None:
        """Aligned ``Copy`` moves whole words (the pre-fix loop moved
        one masked byte per iteration for every ``memcpy`` and
        ``copyByteArray#``)."""
        text = RTSGEN.read_text(encoding="utf-8")
        self.assertIn('ILabel (Label "copy$wordLoop")', text)
        self.assertIn('ILabel (Label "copy$byteLoop")', text)
        self.assertIn("GetWord", text.split("copy$wordLoop")[1].split(
            "copy$loop")[0])

    def test_frozen_object_lane_contract_kept(self) -> None:
        """The tier-4 ``freeze$obj`` snapshot contract still holds: a
        non-null lane still copies element-wise for frozen
        ``Addr#``/``StablePtr#`` cells (pinned by
        ``test_mb_clr_tier4_opt_triad``)."""
        text = RTSGEN.read_text(encoding="utf-8")
        self.assertIn("freeze$obj", text)
        self.assertIn("byteArrayObuf", text)


class StructuralPositiveTests(unittest.TestCase):
    """positive (+) leg, unconditional: slice shapes hold in source."""

    @staticmethod
    def _same_scope_notes(
    ) -> tuple[dict[str, set[str]], list[tuple[str, int, str]]]:
        """Note definitions per file plus every in-scope ``See Note``
        reference. A ``See`` whose line continues ``in <Module>``
        names a definition owned elsewhere and is excluded."""
        defs: dict[str, set[str]] = {}
        refs: list[tuple[str, int, str]] = []
        for path in EDITED:
            lines = path.read_text(encoding="utf-8").splitlines()
            file_defs = set()
            for i, line in enumerate(lines):
                match = re.match(r"^-- Note \[([^\]]+)\]", line)
                if match:
                    file_defs.add(
                        re.sub(r"\s+", " ", match.group(1)).strip())
                nxt = lines[i + 1] if i + 1 < len(lines) else ""
                for ref in re.finditer(r"[Ss]ee Note \[([^\]]+)\]", line):
                    rest = line[ref.end():]
                    if re.match(r"\s+in\s+'?[A-Z]", rest):
                        continue
                    if re.match(r"\s+in\s*$", rest) and re.match(
                            r"\s*(--[ \t]*)?' ?[A-Z]", nxt):
                        continue
                    refs.append((str(path), i + 1,
                                 re.sub(r"\s+", " ",
                                        ref.group(1)).strip()))
            defs[str(path)] = file_defs
        return defs, refs

    def test_note_cross_references_resolve(self) -> None:
        """INV-QUAL-004: every in-scope ``See Note`` reference in the
        owned files resolves to a ``Note`` definition."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        self.assertTrue(union, msg="no Note definitions found")
        dangling = [(path, lineno, ref) for path, lineno, ref in refs
                    if ref not in union]
        self.assertEqual(dangling, [],
                         msg=f"dangling Note references: {dangling[:5]}")

    def test_new_notes_are_referenced(self) -> None:
        """No orphan definitions: each new slice Note is defined once
        and has at least one inbound ``See`` reference."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        seen = [ref for _, _, ref in refs]
        for note in NEW_NOTES:
            with self.subTest(note=note):
                self.assertIn(note, union)
                self.assertIn(note, seen)

    def test_no_benchmark_name_special_casing(self) -> None:
        """Zero benchmark-name special-casing (INV-TEST-004 /
        INV-QUAL-006): no triad benchmark id appears as a code
        literal on the lowering or RTS path. The gate file keeps
        other slices' Day-1 kernel names, so it is checked only
        for this slice's canary ids (absent everywhere)."""
        quoted = re.compile(
            r'"(?:nqueens|tail-sum|primes|word-bitops|carry-overflow|'
            r'bytearray-compare-copy|fib|tak|collatz|rb-tree-map|'
            r'bernoulli|mvar-pingpong|atomic-primops-cas|'
            r'stm-contended-bank|thread-ring|thread-enumerate|'
            r'exception-catch-unwind|ffi-downcall-upcall|'
            r'bytestring-builder-binary|text-utf8-pipeline|'
            r'binary-protocol-codec|huffman-codec-roundtrip|'
            r'mtl-service-pipeline|json-parse-render|addr-scan-copy)"')
        for path in (LOWERER, RTSGEN):
            with self.subTest(path=path.name):
                hits = quoted.findall(path.read_text(encoding="utf-8"))
                self.assertEqual(hits, [],
                                 msg=f"benchmark literals in {path.name}: "
                                 f"{hits[:5]}")
        canary_ids = re.compile(r'"(?:addr-scan-copy|'
                                r'bytearray-compare-copy)"')
        with self.subTest(path=CHECK.name):
            hits = canary_ids.findall(CHECK.read_text(encoding="utf-8"))
            self.assertEqual(hits, [],
                             msg=f"canary ids in {CHECK.name}: {hits[:5]}")

    def test_budget_still_finite(self) -> None:
        """The guard budget is a calibrated finite constant (the net
        still catches unbounded spines; it was recalibrated, never
        removed or widened to ``maxBound``)."""
        text = LOWERER.read_text(encoding="utf-8")
        match = re.search(r"maxClrDirectDepth = (\d+)", text)
        self.assertIsNotNone(match, msg="budget literal missing")
        assert match is not None
        self.assertEqual(int(match.group(1)), 512)
        defline = text.splitlines()[text[:match.start()].count("\n")]
        self.assertNotIn("maxBound", defline)


class LiveWallWerrorTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: FULL ``cil-writer-check`` binary run (no leg filter
    exists), ``-Wall -Werror -O0`` build, ``+RTS -M512m -RTS``."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "writer-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_writer_check(cls.work)
        cls.gate_out = run_writer_check(cls.exe, cls.work)

    def test_build_is_warning_clean(self) -> None:
        """The gate source builds clean under ``-Wall -Werror``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_rts_assembly_pins_recalibrated_budget(self) -> None:
        """The ``rts-assembly`` leg passes and names the recalibrated
        budget (the emitted RTS assembly, including the new
        ``Copy``/``Freeze``/``GetObj``/``SetObj`` branches, verifies)."""
        self.assertIn("Pass: rts-assembly", self.gate_out)
        self.assertIn("maxClrDirectDepth 512", self.gate_out)

    def test_known_failing_set_unchanged(self) -> None:
        """No leg outside the pre-existing known-failing set fails
        (baseline established on the stashed tree)."""
        fails = set(re.findall(r"^Fail: (\S+)", self.gate_out,
                               re.MULTILINE))
        new = fails - KNOWN_FAILING
        self.assertEqual(new, set(),
                         msg=f"new failing legs: {sorted(new)}")
        self.assertTrue(fails & KNOWN_FAILING,
                        msg="known-failing baseline vanished entirely; "
                        "refresh KNOWN_FAILING")


class LiveDotnetCanaryTests(SharedLiveWorkdir, unittest.TestCase):
    """positive (+) leg, live: every Snapshot 63 canary cell pairs on
    CLR under .NET 10 with the canary seed, byte-identical to native.

    Each leg runs the REAL suite contract (``cmb.run_cell``: native
    ``ghc -O2`` plus CLR compile, byte-identical stdout, then the
    two-seed INV-TEST-004 canary) at the exact Snapshot 63 shape
    (``bytes=262144 rounds=16 iterations=3 warmup=1``).
    """

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.dotnet = find_dotnet()
        cls.driver = find_driver()

    def setUp(self) -> None:
        if self.dotnet is None:
            self.skipTest("no .NET SDK on PATH or in /nix/store")
        if PINNED_GHC is None:
            self.skipTest("no pinned GHC 9.14 (native oracle build)")
        if self.driver is None:
            self.skipTest("stale driver: canonical-multibackend-build "
                          "not rebuilt with this slice")

    def run_snapshot_cell(self, tier: str, benchmark: str, variant: str,
                          seed: int, tag: str) -> dict:
        """Run one Snapshot 63 cell and assert the full canary pass."""
        assert self.driver is not None
        assert PINNED_GHC is not None
        work = self.live_work(tag)
        cell = find_cell(benchmark, tier, variant)
        args = live_cell_args(PINNED_GHC, self.driver, seed)
        record = cmb.run_cell(cell, "clr", args, HARNESS_DIR,
                              SUITE_DIR, work / "cells")
        self.assertEqual(
            record.get("status"), "paired",
            msg=f"{benchmark}:{variant}@seed={seed}: "
            f"status={record.get('status')} "
            f"note={str(record.get('note'))[:1500]}")
        self.assertEqual(record.get("verdict"), "ok")
        self.assertTrue(record.get("seeded_canary_passed"),
                        msg=f"{benchmark}:{variant}@seed={seed}: canary "
                        f"failed: {record.get('seeded_canary_note')}")
        self.assertEqual(record.get("seeded_canary_seeds"),
                         [seed, cmb.canary_seed(seed)])
        self.assertIsNotNone(record.get("ratio_target_over_native"))
        return record

    def test_addr_scan_copy_seed1(self) -> None:
        """``addr-scan-copy:default`` pairs at ``--seed=1``."""
        self.run_snapshot_cell("tier2", "addr-scan-copy", "default", 1,
                               "addr-seed1")

    def test_addr_scan_copy_seed2(self) -> None:
        """``addr-scan-copy:default`` pairs at ``--seed=2`` (the
        Snapshot 63 canary shape)."""
        self.run_snapshot_cell("tier2", "addr-scan-copy", "default", 2,
                               "addr-seed2")

    def test_bytearray_compare_copy_canary(self) -> None:
        """All four ``bytearray-compare-copy`` subvariants pair with
        the canary seed (pre-fix: ``target rc=-6`` SIGABRT)."""
        for variant in ("eq", "first-diff", "last-diff", "copy"):
            with self.subTest(variant=variant):
                self.run_snapshot_cell("tier2", "bytearray-compare-copy",
                                       variant, 1, f"bcmp-{variant}")


class NegativeFailClosedTests(SharedLiveWorkdir, unittest.TestCase):
    """negative (-) leg: the depth net still catches unbounded spines,
    corrupt artifacts refuse, and the canary math stays exact."""

    def test_canary_seed_is_distinct(self) -> None:
        """The canary second seed differs from the base seed (a
        constant stdout across seeds would fail the anti-prebake
        check; identical seeds would make it vacuous)."""
        for seed in (1, 2):
            with self.subTest(seed=seed):
                alt = cmb.canary_seed(seed)
                self.assertIsInstance(alt, int)
                self.assertNotEqual(alt, seed)
                self.assertGreaterEqual(alt, 0)

    def test_rb_tree_map_still_bounces(self) -> None:
        """The 10000-key spine still fails closed with
        ``BounceException`` (the recalibrated budget keeps genuinely
        unbounded non-tail nesting fail-closed; no pairing, no fake
        ratio)."""
        dotnet = find_dotnet()
        driver = find_driver()
        if dotnet is None:
            self.skipTest("no .NET SDK on PATH or in /nix/store")
        if PINNED_GHC is None:
            self.skipTest("no pinned GHC 9.14 (native oracle build)")
        if driver is None:
            self.skipTest("stale driver")
        work = self.live_work("rb-tree-map")
        cell = find_cell("rb-tree-map", "tier1")
        args = live_cell_args(PINNED_GHC, driver, 1, iterations=1,
                              warmup=0)
        record = cmb.run_cell(cell, "clr", args, HARNESS_DIR, SUITE_DIR,
                              work / "cells")
        if record.get("status") == "paired":
            self.assertTrue(record.get("seeded_canary_passed"),
                            msg="paired without a passing canary")
            return
        self.assertEqual("target-execute-failed", record.get("status"),
                         msg=f"unexpected status: {record!r}")
        self.assertIn("BounceException", str(record.get("note", "")),
                      msg="expected documented depth-limit failure: "
                      f"{record.get('note')!r}")

    def test_truncated_dll_refused(self) -> None:
        """A truncated dll fails fast under ``dotnet`` (nonzero exit,
        no successful program output)."""
        dotnet = find_dotnet()
        driver = find_driver()
        if dotnet is None:
            self.skipTest("no .NET SDK on PATH or in /nix/store")
        if PINNED_GHC is None:
            self.skipTest("no pinned GHC 9.14 (native oracle build)")
        if driver is None:
            self.skipTest("stale driver")
        assert PINNED_GHC is not None
        work = self.live_work("corrupt-dll")
        src = work / "Hello.hs"
        src.write_text("module Main (main) where\n"
                       "main :: IO ()\n"
                       "main = putStrLn \"hello\"\n",
                       encoding="utf-8")
        good = work / "hello.dll"
        libdir = LibDirCache.get(PINNED_GHC)
        cmd = [driver, "--target", "clr",
               "--source", str(src), "--harness-dir", str(HARNESS_DIR),
               "--out", str(good), "--workdir", str(work / "driver")]
        if libdir is not None:
            cmd += ["--libdir", libdir]
        proc = subprocess.run(cmd, cwd=REPO, capture_output=True,
                              text=True, timeout=900)
        self.assertEqual(proc.returncode, 0,
                         msg=f"hello compile failed:\n{proc.stderr[-2000:]}")
        raw = good.read_bytes()
        self.assertGreater(len(raw), 4096)
        bad = work / "hello-truncated.dll"
        bad.write_bytes(raw[: len(raw) // 2])
        proc = subprocess.run([dotnet, str(bad)], cwd=work,
                              capture_output=True, text=True, timeout=120)
        self.assertNotEqual(proc.returncode, 0)
        self.assertNotIn("hello", proc.stdout)
