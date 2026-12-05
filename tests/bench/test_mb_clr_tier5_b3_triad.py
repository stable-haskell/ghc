"""P0 mstg-multibackend CLR triad: MutVar compare-exchange + single-cap audit.

Unblocks ``casMutVar#`` (refused as ``unknown primop``) by lowering it
to the single canonical ``GhcMutVar.CompareExchange`` read-compare-
conditional-write lane (single-capability exact, pointer-equality
compare matching the native CAS, previous value out through the
duplicating erased-state carrier), and pins the frozen-single-cap
optimizer telemetry (``singleCapSavings``) with verify-plus-simulate
differential equivalence through the optimizer.

Owned paths (this test plus)::

    native-hs/clr/JstgToCil.hs
    native-hs/clr/GhcClrRtsGen.hs
    native-hs/clr/ClrAotSingleCapOpt.hs
    native-hs/clr/MbClrTier5B3Check.hs
    tests/bench/test_mb_clr_tier5_b3_triad.py

Slice overview: the CLR backend now supports the MutVar CAS family
(``casMutVar#``) alongside the existing word-lane CAS and swap lanes,
and the single-cap optimizer reports the barriers it removes.

Run::

    python3 -m unittest tests.bench.test_mb_clr_tier5_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``mb-clr-tier5-b3-check`` binary with ``-Wall -Werror -O0`` and
runs it, asserting the exact triad tally. A second leg rebuilds the
FULL ``cil-writer-check`` binary and asserts the pre-existing
known-failing set is unchanged (no regressions from the new lowering
or RTS lane). Live ``dotnet`` legs need the pinned GHC 9.14 frontend,
a fresh ``canonical-multibackend-compile`` (``make
canonical-multibackend-build``), and .NET 10; they skip honestly
otherwise.
"""

from __future__ import annotations

import glob
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from shutil import which

REPO = Path(__file__).resolve().parents[2]
SUITE_DIR = REPO / "benchmarks" / "suite"
HARNESS_DIR = REPO / "benchmarks" / "harness"
LOWERER = REPO / "native-hs" / "clr" / "JstgToCil.hs"
RTSGEN = REPO / "native-hs" / "clr" / "GhcClrRtsGen.hs"
SINGLECAP = REPO / "native-hs" / "clr" / "ClrAotSingleCapOpt.hs"
CHECK = REPO / "native-hs" / "clr" / "MbClrTier5B3Check.hs"
EDITED = [LOWERER, RTSGEN, SINGLECAP, CHECK]
NEW_NOTES = ["MutVar Compare-Exchange"]
COMPILER = REPO / ".build" / "native-cli" / "bin" / \
    "canonical-multibackend-compile"
#: Files embedded in the driver binary (the leg-only check files ship
#: in their own binaries, not the driver, so they are excluded from
#: the driver freshness guard).
DRIVER_SOURCES = [LOWERER, RTSGEN]
#: Legs failing identically on the pre-slice baseline (established on
#: the stashed tree; out of scope for this slice).
KNOWN_FAILING = frozenset({
    "end-to-end", "combined-evaldll", "foreign-clock", "phase2b-kernels",
})
#: Slice commit subject prefix (safe ``git log`` resolution; falls
#: back to ``git status`` only when the commit is absent, e.g. running
#: the test before committing).
SLICE_PREFIX = "mb-clr-tier5-b3:"
#: Files this slice may touch (the four implementation/check files
#: plus this triad test).
OWNED = {
    "native-hs/clr/JstgToCil.hs",
    "native-hs/clr/GhcClrRtsGen.hs",
    "native-hs/clr/ClrAotSingleCapOpt.hs",
    "native-hs/clr/MbClrTier5B3Check.hs",
    "tests/bench/test_mb_clr_tier5_b3_triad.py",
}


def find_dotnet() -> str | None:
    """Resolve a .NET 10 ``dotnet`` (PATH first, then the Nix store)."""
    found = which("dotnet")
    if found:
        return found
    for candidate in sorted(
            glob.glob("/nix/store/*dotnet-sdk-10.0.302/share/dotnet/dotnet")):
        if Path(candidate).is_file():
            return candidate
    return None


def find_pinned_ghc() -> str | None:
    """Resolve the pinned GHC 9.14 frontend (INV-COMP-001)."""
    candidates: list[str] = []
    found = which("ghc")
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


def slice_rev() -> str:
    """The slice intro commit hash, or "" when absent (pre-commit)."""
    try:
        proc = subprocess.run(
            ["git", "log", "-n", "1", f"--grep=^{SLICE_PREFIX}",
             "--format=%H"],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return ""
    if proc.returncode != 0:
        return ""
    return proc.stdout.strip()


def touched_paths() -> list[str] | None:
    """Paths touched by the slice commit, or None when the commit is
    absent (callers fall back to ``git status``)."""
    rev = slice_rev()
    if not rev:
        return None
    try:
        proc = subprocess.run(
            ["git", "diff-tree", "--no-commit-id", "--name-only",
             "-r", rev],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return [ln.strip() for ln in proc.stdout.splitlines() if ln.strip()]


def status_paths() -> list[str]:
    """Working-tree paths from ``git status`` (fallback only)."""
    try:
        proc = subprocess.run(
            ["git", "status", "--porcelain"],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return []
    if proc.returncode != 0:
        return []
    paths = []
    for line in proc.stdout.splitlines():
        path = line[3:] if len(line) > 3 else line
        path = path.strip().strip('"')
        if path:
            paths.append(path)
    return paths


def compile_check(src: Path, work: Path, tag: str) -> tuple[Path, Path]:
    """Build a gate binary (``-Wall -Werror -O0``) into ``work``.

    Returns the ``(build.log, check-exe)`` pair. Raises SkipTest when
    no pinned toolchain exists, AssertionError when the present
    toolchain fails the gate build.
    """
    if PINNED_GHC is None:
        raise unittest.SkipTest("no pinned GHC 9.14 (gate build)")
    log = work / f"{tag}-build.log"
    exe = work / f"{tag}-check"
    cmd = [PINNED_GHC, "--make", "-O0", "-Wall", "-Werror", "-threaded",
           "-rtsopts", "-hide-all-packages", "-package", "base",
           "-package", "bytestring", "-package", "containers",
           "-package", "directory", "-package", "filepath",
           "-package", "process", "-inative-hs/clr", "-inative-hs/jstg",
           "-main-is", "Main", str(src),
           "-outputdir", str(work / f"{tag}-obj"), "-o", str(exe)]
    try:
        with open(log, "w", encoding="utf-8") as handle:
            proc = subprocess.run(cmd, cwd=REPO, stdout=handle,
                                  stderr=subprocess.STDOUT, text=True,
                                  timeout=1500)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            f"{tag} build timed out: {exc}")
    if proc.returncode != 0 or not exe.is_file():
        raise AssertionError(
            f"{tag} -Wall -Werror build failed:\n"
            + log.read_text(encoding="utf-8")[-4000:])
    return log, exe


def run_gate(exe: Path, work: Path, out_name: str,
             timeout: int = 1800) -> str:
    """Run a gate binary (``+RTS -M512m -RTS`` heap cap). Exit 0/1 both
    mean "ran to verdicts" (1 = known-failing legs failed); anything
    else is a crash."""
    out = work / out_name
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


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live CLR legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(
            prefix="mb-clr-tier5-b3-")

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


class RegressionTier5B3Tests(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present."""

    def test_casmutvar_lowering_present(self) -> None:
        """The ``casMutVar#`` admission (dispatch arm, lowering, call
        site, and Note) exists with exact shapes (the pre-fix backend
        refused it with ``unknown primop``)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("| name == \"casMutVar#\" ->", text)
        self.assertIn("lowerCasMutVar (stripVoidArgs args)", text)
        self.assertIn("lowerCasMutVar :: [Ast.AstArg]", text)
        self.assertIn("mutVarCas = CallSite mutVarRef", text)
        self.assertIn("Note [MutVar Compare-Exchange]", text)
        self.assertIn("primop arity mismatch: casMutVar#", text)

    def test_compare_exchange_rts_present(self) -> None:
        """The canonical ``GhcMutVar.CompareExchange`` lane exists
        (zero-alloc read-compare-conditional-write, previous value
        out, single-capability exact)."""
        text = RTSGEN.read_text(encoding="utf-8")
        for frag in ("\"CompareExchange\"", "cmpx$skip",
                     "ICeq, IBrFalse",
                     "previous value",
                     "Single-capability compare-exchange"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_single_cap_savings_present(self) -> None:
        """The optimizer telemetry exists and stays additive (gate
        semantics untouched)."""
        text = SINGLECAP.read_text(encoding="utf-8")
        self.assertIn("singleCapSavings", text)
        self.assertIn("singleCapSavings :: Bool -> [String]", text)
        self.assertIn("clrIsFixedSingleCap isAot rtsOpts", text)

    def test_slice_leg_present(self) -> None:
        """The in-tree ``mb-clr-tier5-b3`` leg and its kernel tables
        exist with the exact triad counts (5 simulated goldens, 1
        fail-closed simulation, 2 lowering refusals)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("legMbClrTier5B3", text)
        self.assertIn('"mb-clr-tier5-b3"', text)
        for golden in (('("cm_casWin", 10)'),
                       ('("cm_casWinRead", 20)'),
                       ('("cm_casLose", 10)'),
                       ('("cm_casLoseRead", 10)'),
                       ('("cm_swap", 7)')):
            with self.subTest(golden=golden):
                self.assertIn(golden, text)

    def test_spot_goldens_pinned(self) -> None:
        """Spot simulation goldens (regression anchors: the winning
        CAS returns the resident value, the losing CAS returns the
        current contents and stores nothing)."""
        text = CHECK.read_text(encoding="utf-8")
        for golden in ('"cm_casWin"', '"cm_casLose"',
                       '"cm_nullCas"',
                       '"casMutVar-arity"', '"unknown-primop"',
                       '"corrupt dll accepted"'):
            with self.subTest(golden=golden):
                self.assertIn(golden, text)

    def test_refusal_classes_pinned(self) -> None:
        """Misshapen CAS calls stay ``primop-arity``; unknown primops
        stay ``unknown-primop`` (fail-closed taxonomy)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('has "primop arity mismatch: " = "primop-arity"',
                      text)
        self.assertIn('has "unknown primop: " = "unknown-primop"',
                      text)

    def test_slice_commit_scope(self) -> None:
        """The slice commit (or, pre-commit, the working tree) touches
        only owned files (safe ``git log`` resolution, zero bare
        ``git status`` when the commit exists)."""
        paths = touched_paths()
        if paths is None:
            paths = status_paths()
        for path in paths:
            if not path or path.startswith(".build/") or path == ".build":
                continue
            if path.endswith("/"):
                continue
            with self.subTest(path=path):
                self.assertIn(path, OWNED,
                              msg=f"unowned file touched: {path}")


class StructuralPositiveTests(unittest.TestCase):
    """positive (+) leg, unconditional: MSTG/CIL shapes hold in source."""

    @staticmethod
    def _same_scope_notes(
    ) -> tuple[dict[str, set[str]], list[tuple[str, int, str]]]:
        """Note definitions per file plus every in-scope ``See Note``
        reference (same rule as the sibling triads)."""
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
                for ref in re.finditer(r"[Ss]ee Note \[([^\]]+)\]", line):
                    rest = line[ref.end():]
                    if re.match(r"\s+in\s+'?[A-Z]", rest):
                        continue
                    refs.append((str(path), i + 1,
                                 re.sub(r"\s+", " ", ref.group(1)).strip()))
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
        """No orphan definitions: the new slice Note is defined once
        and has at least one inbound ``See`` reference."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        seen = [ref for _, _, ref in refs]
        for note in NEW_NOTES:
            with self.subTest(note=note):
                self.assertIn(note, union)
                self.assertIn(note, seen)

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no triad
        # benchmark id may appear as a code literal on the lowering
        # path or in the slice leg.
        quoted = re.compile(
            r'"(?:nqueens|tail-sum|primes|word-bitops|carry-overflow|'
            r'bytearray-compare-copy|fib|tak|collatz|rb-tree-map|'
            r'bernoulli|mvar-pingpong|atomic-primops-cas|'
            r'stm-contended-bank|thread-ring|thread-enumerate|'
            r'exception-catch-unwind|ffi-downcall-upcall|'
            r'bytestring-builder-binary|text-utf8-pipeline|'
            r'binary-protocol-codec|huffman-codec-roundtrip|'
            r'mtl-service-pipeline|json-parse-render|addr-scan-copy)"')
        for path in EDITED:
            with self.subTest(path=path.name):
                hits = quoted.findall(path.read_text(encoding="utf-8"))
                self.assertEqual(hits, [],
                                 msg=f"benchmark literals in {path.name}: "
                                 f"{hits[:5]}")


class LiveSliceGateTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the ``mb-clr-tier5-b3-check`` binary,
    ``-Wall -Werror -O0`` build, ``+RTS -M512m -RTS``."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "slice-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(CHECK, cls.work, "t5b3")
        cls.gate_out = run_gate(cls.exe, cls.work, "t5b3-check.out")

    def test_build_is_warning_clean(self) -> None:
        """The slice gate source builds clean under ``-Wall -Werror``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_tier5_b3_leg_passes(self) -> None:
        """The slice leg passes with the exact triad counts."""
        self.assertIn(
            "Pass: mb-clr-tier5-b3 "
            "-- simPositives=5 simNegatives=1 lowerNegatives=2",
            self.gate_out)


class LiveFullGateNoRegressionTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: FULL ``cil-writer-check`` binary run (no leg filter
    exists), ``-Wall -Werror -O0`` build, ``+RTS -M512m -RTS``."""

    FULL_CHECK = REPO / "native-hs" / "clr" / "CilDllWriterCheck.hs"

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "full-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(cls.FULL_CHECK, cls.work,
                                         "full")
        cls.gate_out = run_gate(cls.exe, cls.work, "full-check.out")

    def test_build_is_warning_clean(self) -> None:
        """The full gate source builds clean under ``-Wall -Werror``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_known_failing_set_unchanged(self) -> None:
        """No leg outside the pre-existing known-failing set fails
        (baseline established on the pre-slice tree)."""
        fails = set(re.findall(r"^Fail: (\S+)", self.gate_out,
                               re.MULTILINE))
        new = fails - KNOWN_FAILING
        self.assertEqual(new, set(),
                         msg=f"new failing legs: {sorted(new)}")
        self.assertTrue(fails & KNOWN_FAILING,
                        msg="known-failing baseline vanished entirely; "
                        "refresh KNOWN_FAILING")


class LiveDotnetCasTests(SharedLiveWorkdir, unittest.TestCase):
    """positive (+) leg, live: native oracle vs CLR target under
    .NET 10, byte-identical stdout."""

    CAS_WIN_SRC = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..))
newCell :: a -> IO (MutVar# RealWorld a)
newCell x = IO (\\s -> case newMutVar# x s of (# s1, m #) -> (# s1, m #))
readCell :: MutVar# RealWorld a -> IO a
readCell m = IO (\\s -> case readMutVar# m s of (# s1, x #) -> (# s1, x #))
casCell :: MutVar# RealWorld a -> a -> a -> IO a
casCell m e n = IO (\\s -> case casMutVar# m e n s of (# s1, p #) -> (# s1, p #))
main :: IO ()
main = do
  m <- newCell (10 :: Int)
  cur <- readCell m
  prev <- casCell m cur 20
  back <- readCell m
  print (prev, back)
"""

    CAS_LOSE_SRC = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..))
newCell :: a -> IO (MutVar# RealWorld a)
newCell x = IO (\\s -> case newMutVar# x s of (# s1, m #) -> (# s1, m #))
readCell :: MutVar# RealWorld a -> IO a
readCell m = IO (\\s -> case readMutVar# m s of (# s1, x #) -> (# s1, x #))
casCell :: MutVar# RealWorld a -> a -> a -> IO a
casCell m e n = IO (\\s -> case casMutVar# m e n s of (# s1, p #) -> (# s1, p #))
main :: IO ()
main = do
  m <- newCell (10 :: Int)
  prev <- casCell m 99 20
  back <- readCell m
  print (prev, back)
"""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.dotnet = find_dotnet()
        cls.driver = find_driver()
        cls.libdir = LibDirCache.get(PINNED_GHC) if PINNED_GHC else None

    def setUp(self) -> None:
        if self.dotnet is None:
            self.skipTest("no .NET SDK on PATH (dotnet missing)")
        if PINNED_GHC is None or self.libdir is None:
            self.skipTest("no pinned GHC 9.14 (native oracle build)")
        if self.driver is None:
            self.skipTest("stale driver: canonical-multibackend-build "
                          "not rebuilt with this slice")

    @staticmethod
    def _run(exe: str, args: list[str], cwd: Path,
             timeout: int = 600) -> subprocess.CompletedProcess[str]:
        return subprocess.run([exe, *args], cwd=cwd, capture_output=True,
                              text=True, timeout=timeout)

    def compile_native(self, src: Path, out: Path) -> None:
        assert PINNED_GHC is not None
        cmd = [PINNED_GHC, "--make", "-O2", str(src), "-o", str(out),
               f"-i{HARNESS_DIR}", "-outputdir",
               str(out.parent / "obj-native")]
        proc = self._run(cmd[0], cmd[1:], src.parent, timeout=900)
        self.assertEqual(proc.returncode, 0,
                         msg=f"native build failed:\n{proc.stderr[-3000:]}")

    def compile_target(self, src: Path, out_dll: Path, work: Path) -> None:
        assert self.driver is not None and self.libdir is not None
        cmd = [self.driver, "--target", "clr",
               "--source", str(src), "--harness-dir", str(HARNESS_DIR),
               "--out", str(out_dll), "--workdir", str(work),
               "--libdir", self.libdir]
        proc = self._run(cmd[0], cmd[1:], REPO, timeout=900)
        self.assertEqual(proc.returncode, 0,
                         msg="target build failed:\n"
                         f"{proc.stderr[-3000:]}\n{proc.stdout[-3000:]}")
        self.assertTrue(out_dll.is_file(), msg="no dll emitted")

    def assert_native_target_parity(self, tag: str, src_text: str,
                                    run_args: list[str]) -> None:
        """Compile ``src_text`` natively (oracle) and to CLR; stdout and
        exit status must match byte-for-byte."""
        work = self.live_work(tag)
        src = work / "Main.hs"
        src.write_text(src_text, encoding="utf-8")
        native_exe = work / "native-bench"
        target_dll = work / "target.dll"
        self.compile_native(src, native_exe)
        self.compile_target(src, target_dll, work / "driver-work")
        native = self._run(str(native_exe), run_args, work)
        target = self._run(self.dotnet, [str(target_dll), *run_args],
                           work)
        self.assertEqual(target.returncode, native.returncode,
                         msg=f"exit mismatch native={native.returncode} "
                         f"target={target.returncode}\n"
                         f"target stderr:\n{target.stderr[-3000:]}")
        self.assertEqual(target.stdout, native.stdout,
                         msg="native/target stdout diverged")

    def test_live_cas_win(self) -> None:
        """regression 1: read-then-CAS wins on both backends
        (``(10,20)``); refused at lowering before the slice."""
        self.assert_native_target_parity(
            "cas-win", self.CAS_WIN_SRC, [])

    def test_live_cas_lose(self) -> None:
        """regression 2: CAS against a distinct object loses on both
        backends (``(10,10)``); refused at lowering before the slice."""
        self.assert_native_target_parity(
            "cas-lose", self.CAS_LOSE_SRC, [])


class NegativeFailClosedTests(unittest.TestCase):
    """negative (-) leg: refusal taxonomy, canaries, artifact shape."""

    def test_refusal_taxonomy_stable(self) -> None:
        """The fail-closed shapes keep their classes and sites."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('has "primop arity mismatch: " = "primop-arity"',
                      text)
        self.assertIn('has "unknown primop: " = "unknown-primop"',
                      text)
        self.assertGreaterEqual(
            len(re.findall(r'throwL \("primop arity mismatch', text)), 8)

    def test_negative_canaries_present(self) -> None:
        """The sim negative (null-cell CAS) and the two lowering
        refusals exist in the leg, plus the truncated-assembly
        refusal."""
        text = CHECK.read_text(encoding="utf-8")
        for name in ("cmNullCas", "cm_nullCas",
                     "cm_casWin", "cm_casLose"):
            with self.subTest(name=name):
                self.assertIn(name, text)
        for name in ("casMutVar-arity", "unknown-primop"):
            with self.subTest(neg=name):
                self.assertIn(f'("{name}", ', text)
        self.assertIn('"corrupt dll accepted"', text)

    def test_single_cap_identities_pinned(self) -> None:
        """Out-of-gate optimizer inputs stay the identity with zero
        savings (single-cap specialization never fires by accident)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("out-of-gate pass is not the identity", text)
        self.assertIn("savings nonzero out of gate", text)
        opt = SINGLECAP.read_text(encoding="utf-8")
        self.assertIn("otherwise = asm", opt)

    def test_no_new_flags(self) -> None:
        """Zero new flags: the slice must not add compiler flags."""
        out = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"),
             "--check"],
            cwd=REPO, capture_output=True, text=True, timeout=120)
        self.assertEqual(out.returncode, 0,
                         msg="flag sprawl audit failed:\n"
                         f"{out.stdout[-2000:]}\n{out.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
