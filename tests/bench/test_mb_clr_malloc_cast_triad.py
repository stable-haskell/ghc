"""P0 mstg-multibackend CLR triad: C-memory foreign calls + carrier casts.

Unblocks ``addr-scan-copy:default`` (``unsupported foreign operation:
malloc``), ``atomic-primops-cas:default`` and
``bytearray-compare-copy:copy`` (runtime ``InvalidCastException:
Object[] -> GhcByteArray``) on CLR (.NET 10).

Owned paths (this test plus)::

    native-hs/clr/JstgToCil.hs
    native-hs/clr/CilDllWriter.hs
    native-hs/clr/CilDllWriterCheck.hs
    native-hs/clr/CilSimOracle.hs
    tests/bench/test_mb_clr_malloc_cast_triad.py

Slice overview: the CLR backend now lowers the C heap family
(``malloc``/``calloc``/``realloc``/``free``/``memcpy``/``memmove``) to
``GhcByteArray``-backed ``GhcAddr`` values, and every payload-carrying
stateful result rides the duplicating ``V2(payload, payload)``
carrier so one-binder (dropped-state) and two-binder consumers both
project the payload (see Notes ``[C-Memory Foreign Calls]`` and
``[Erased-State Result Carrier]`` in ``JstgToCil.hs``).

Run::

    python3 -m unittest tests.bench.test_mb_clr_malloc_cast_triad -v

The source-shape legs need no toolchain. The ``check-cil-writer``
gate leg rebuilds the gate binary with ``-Wall -Werror -O0`` (the
tree recipe ``-O1`` OOMs the code generator under shared-lane load;
the warning gate is opt-level independent) and runs the FULL gate
binary (it exposes no leg filter, only ``--boot DIR``), asserting the
slice leg verdict plus the known-failing set. Live ``dotnet`` legs
need the pinned GHC 9.14 frontend, a fresh
``canonical-multibackend-compile`` (``make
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
WRITER = REPO / "native-hs" / "clr" / "CilDllWriter.hs"
CHECK = REPO / "native-hs" / "clr" / "CilDllWriterCheck.hs"
SIMORACLE = REPO / "native-hs" / "clr" / "CilSimOracle.hs"
EDITED = [LOWERER, WRITER, CHECK, SIMORACLE]
NEW_NOTES = ["C-Memory Foreign Calls", "Erased-State Result Carrier"]
COMPILER = REPO / ".build" / "native-cli" / "bin" / \
    "canonical-multibackend-compile"
#: Files embedded in the driver binary (the leg-only check file ships
#: in ``cil-writer-check``, not the driver, so it is excluded from the
#: driver freshness guard).
DRIVER_SOURCES = [LOWERER, WRITER, SIMORACLE]
#: Legs failing identically on the stashed baseline (pre-existing,
#: out of scope for this slice).
KNOWN_FAILING = frozenset({
    "end-to-end", "combined-evaldll", "foreign-clock", "phase2b-kernels",
})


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
    """Run the FULL gate binary (``+RTS -M512m -RTS`` heap cap; no leg
    filter exists). Exit 0/1 both mean "ran to verdicts" (1 = the
    known-failing legs failed); anything else is a crash."""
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


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live CLR legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(
            prefix="mb-clr-malloc-cast-")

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


class RegressionMallocCastTests(unittest.TestCase):
    """regression leg: every shape this slice repairs is pinned present."""

    def test_c_memory_admission_present(self) -> None:
        """The C heap family admission predicate and lowering exist with
        exact shapes (the pre-fix backend refused ``malloc`` with
        ``unsupported foreign operation``)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("isCMemoryCall", text)
        self.assertIn("lowerCMemory", text)
        self.assertIn("Note [C-Memory Foreign Calls]", text)
        for label in ('"malloc"', '"calloc"', '"realloc"', '"free"',
                      '"memcpy"', '"memmove"'):
            with self.subTest(label=label):
                self.assertIn(label, text)

    def test_carrier_fix_present(self) -> None:
        """The duplicating carrier and its Note exist (the pre-fix
        erased-state path returned the raw payload, which one-binder
        consumers mis-projected as ``item1``)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("repairDupState", text)
        self.assertIn("Note [Erased-State Result Carrier]", text)
        self.assertIn(
            "Re-pair a reference payload into both carrier lanes", text)

    def test_refusal_classes_pinned(self) -> None:
        """Unknown C labels stay ``foreign``; misshapen admitted calls
        stay ``primop-arity`` (fail-closed taxonomy)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('has "unsupported foreign operation" = "foreign"',
                      text)
        self.assertIn('has "primop arity mismatch: " = "primop-arity"',
                      text)

    def test_malloc_cast_leg_present(self) -> None:
        """The in-tree ``mb-clr-malloc-cast`` leg and its kernel tables
        exist with the exact triad counts (8 simulated goldens, 3
        fail-closed simulations, 5 lowering refusals)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("legMbClrMallocCast", text)
        self.assertIn('"mb-clr-malloc-cast"', text)
        for golden in ('("mc_soloNew", 171)', '("mc_pairNew", 77)',
                       '("mc_cas", 41)', '("mc_copy", 77)',
                       '("mc_cmp", 0)', '("mc_cmem", 248)',
                       '("mc_cmem2", 1)', '("mc_mvar", 42)'):
            with self.subTest(golden=golden):
                self.assertIn(golden, text)

    def test_spot_goldens_pinned(self) -> None:
        """Spot simulation goldens (regression anchors: the solo-carrier
        kernels failed in the simulator before the slice, and the
        C-memory chain refused at lowering)."""
        text = CHECK.read_text(encoding="utf-8")
        for golden in ('("mc_soloNew", 171)',
                       '("mc_cmem", 248)',
                       '("mc_cmem2", 1)',
                       '("mc_mvar", 42)',
                       '"mc_nullMemcpy"',
                       '"mc_oobRead"',
                       '"mc_wfcAbort"'):
            with self.subTest(golden=golden):
                self.assertIn(golden, text)

    def test_blocking_mvar_present(self) -> None:
        """The blocking cell lowering and its Note exist (the pre-fix
        backend threw ``MVarEmptyException`` on an empty take, which
        fails every contended ``takeMVar#``)."""
        rts = (REPO / "native-hs" / "clr" / "GhcClrRtsGen.hs").read_text(
            encoding="utf-8")
        for frag in ("Note [Blocking MVar Takes]",
                     "monitorWaitSite",
                     "monitorPulseAllSite",
                     "take$loop",
                     "take$wait"):
            with self.subTest(frag=frag):
                self.assertIn(frag, rts)
        self.assertNotIn("MVarEmptyException", rts)
        sim = SIMORACLE.read_text(encoding="utf-8")
        self.assertIn("doFrameworkLeaf", sim)

    def test_frozen_callstack_present(self) -> None:
        """The frozen-evidence ``ioError`` lowering and its Note exist
        (the pre-fix backend refused ``addr-scan-copy`` with
        ``unsupported higher-order global:
        ...withFrozenCallStack``)."""
        text = LOWERER.read_text(encoding="utf-8")
        for frag in ("isIOErrorFn",
                     "CanonIOError",
                     "Note [Frozen Call Stacks and IO Errors]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)


class StructuralPositiveTests(unittest.TestCase):
    """positive (+) leg, unconditional: MSTG/CIL shapes hold in source."""

    @staticmethod
    def _same_scope_notes(
    ) -> tuple[dict[str, set[str]], list[tuple[str, int, str]]]:
        """Note definitions per file plus every in-scope ``See Note``
        reference.

        A reference whose line continues ``in <Module>`` names a
        definition owned by another module (out of scope for this
        slice) and is excluded; every other reference must resolve to
        a definition in the same file or another owned file.
        """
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
        owned files resolves to a ``Note`` definition (whitespace- and
        line-wrap-insensitive; cross-module ``in <Module>`` cites are
        owned elsewhere and excluded)."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        self.assertTrue(union, msg="no Note definitions found")
        dangling = [(path, lineno, ref) for path, lineno, ref in refs
                    if ref not in union]
        self.assertEqual(dangling, [],
                         msg=f"dangling Note references: {dangling[:5]}")

    def test_new_notes_are_referenced(self) -> None:
        """No orphan definitions: each new slice Note is defined once
        and has at least one inbound ``See`` reference (the prose and
        the code stay linked)."""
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
        # path or in the malloc/cast slice region.
        quoted = re.compile(
            r'"(?:nqueens|tail-sum|primes|word-bitops|carry-overflow|'
            r'bytearray-compare-copy|fib|tak|collatz|rb-tree-map|'
            r'bernoulli|mvar-pingpong|atomic-primops-cas|'
            r'stm-contended-bank|thread-ring|thread-enumerate|'
            r'exception-catch-unwind|ffi-downcall-upcall|'
            r'bytestring-builder-binary|text-utf8-pipeline|'
            r'binary-protocol-codec|huffman-codec-roundtrip|'
            r'mtl-service-pipeline|json-parse-render|addr-scan-copy)"')
        with self.subTest(path=LOWERER.name):
            hits = quoted.findall(LOWERER.read_text(encoding="utf-8"))
            self.assertEqual(hits, [],
                             msg=f"benchmark literals in {LOWERER.name}: "
                             f"{hits[:5]}")
        with self.subTest(path="CilDllWriterCheck.hs[tmc]"):
            hits = quoted.findall(self._tmc_section())
            self.assertEqual(hits, [],
                             msg="benchmark literals in tmc section: "
                             f"{hits[:5]}")

    @staticmethod
    def _tmc_section() -> str:
        """The malloc/cast slice region of the leg file (section header
        to the next divider): the pre-existing kernel suite elsewhere
        in the file predates this slice and is out of scope."""
        lines = CHECK.read_text(encoding="utf-8").splitlines(keepends=True)
        start = next(i for i, line in enumerate(lines)
                     if "mb-clr-malloc-cast:" in line)
        end = next(i for i, line in enumerate(lines)
                   if i > start and re.match(r"^-- -+$", line))
        return "".join(lines[start:end])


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

    def test_malloc_cast_leg_passes(self) -> None:
        """The slice leg passes with the exact triad counts."""
        self.assertIn(
            "Pass: mb-clr-malloc-cast "
            "-- simPositives=8 simNegatives=3 lowerNegatives=5",
            self.gate_out)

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


class LiveDotnetMallocCastTests(SharedLiveWorkdir, unittest.TestCase):
    """positive (+) leg, live: native oracle vs CLR target under
    .NET 10, byte-identical stdout (harness timings live in the
    sidecar file, never on stdout)."""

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

    def assert_native_target_parity(self, tag: str, src: Path,
                                    run_args: list[str]) -> None:
        """Compile ``src`` natively (oracle) and to CLR; stdout and
        exit status must match byte-for-byte, and the CLR output must
        show no ``InvalidCastException``."""
        work = self.live_work(tag)
        native_exe = work / "native-bench"
        target_dll = work / "target.dll"
        self.compile_native(src, native_exe)
        self.compile_target(src, target_dll, work / "driver-work")
        native = self._run(str(native_exe), run_args, work)
        target = self._run(self.dotnet, [str(target_dll), *run_args],
                           work)
        self.assertNotIn("InvalidCastException",
                         target.stderr + target.stdout)
        self.assertEqual(target.returncode, native.returncode,
                         msg=f"exit mismatch native={native.returncode} "
                         f"target={target.returncode}\n"
                         f"target stderr:\n{target.stderr[-3000:]}")
        self.assertEqual(target.stdout, native.stdout,
                         msg="native/target stdout diverged")

    def test_live_addr_scan_copy(self) -> None:
        """regression 1: ``addr-scan-copy`` — refused at lowering
        before the slice; now runs clean (malloc/memcpy/free)."""
        self.assert_native_target_parity(
            "addr-scan-copy",
            SUITE_DIR / "tier2" / "addr-scan-copy" / "Main.hs",
            ["--bytes=256", "--rounds=1"])

    def test_live_bytearray_copy(self) -> None:
        """regression 2a: ``bytearray-compare-copy:copy`` — threw
        ``Object[] -> GhcByteArray`` ``InvalidCastException`` before
        the slice; now matches the oracle."""
        self.assert_native_target_parity(
            "bytearray-copy",
            SUITE_DIR / "tier2" / "bytearray-compare-copy" / "Main.hs",
            ["--subvariant=copy", "--bytes=64", "--rounds=1"])

    def test_live_atomic_cas(self) -> None:
        """regression 2b: ``atomic-primops-cas`` — threw
        ``InvalidCastException`` before the slice; now matches the
        oracle."""
        self.assert_native_target_parity(
            "atomic-cas",
            SUITE_DIR / "tier3" / "atomic-primops-cas" / "Main.hs",
            ["--workers=2", "--increments=100", "--seed=1"])

    def test_live_mmap_refusal(self) -> None:
        """``mmap`` stays unsupported: the driver refuses with
        ``CANONICAL_COMPILE_UNSUPPORTED`` and emits no dll.

        The foreign call is sequenced into ``main`` so dead-code
        elimination cannot drop it before lowering (a vacuous
        unused import would make this refusal check meaningless).
        """
        work = self.live_work("mmap-refusal")
        src = work / "Mmap.hs"
        src.write_text("module Main (main) where\n"
                       "import GHC.Ptr (Ptr)\n"
                       "foreign import ccall unsafe \"mmap\" c_mmap "
                       ":: Int -> Int -> Int -> Int -> Int -> Int -> IO "
                       "(Ptr a)\n"
                       "main :: IO ()\n"
                       "main = do\n"
                       "  ptr <- c_mmap 0 8 0 0 0 0\n"
                       "  print ptr\n",
                       encoding="utf-8")
        out_dll = work / "mmap.dll"
        assert self.driver is not None and self.libdir is not None
        cmd = [self.driver, "--target", "clr",
               "--source", str(src), "--harness-dir", str(HARNESS_DIR),
               "--out", str(out_dll), "--workdir", str(work / "driver"),
               "--libdir", self.libdir]
        proc = self._run(cmd[0], cmd[1:], REPO, timeout=900)
        combined = proc.stdout + proc.stderr
        self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", combined)
        self.assertIn("mmap", combined)
        self.assertFalse(out_dll.exists())

    def test_live_corrupt_dll_refused(self) -> None:
        """A truncated dll fails fast under ``dotnet`` (nonzero exit,
        no successful program output)."""
        work = self.live_work("corrupt-dll")
        src = work / "Hello.hs"
        src.write_text("module Main (main) where\n"
                       "main :: IO ()\n"
                       "main = putStrLn \"hello\"\n",
                       encoding="utf-8")
        good = work / "hello.dll"
        self.compile_target(src, good, work / "driver-work")
        raw = good.read_bytes()
        self.assertGreater(len(raw), 4096)
        bad = work / "hello-truncated.dll"
        bad.write_bytes(raw[: len(raw) // 2])
        proc = self._run(self.dotnet, [str(bad)], work, timeout=120)
        self.assertNotEqual(proc.returncode, 0)
        self.assertNotIn("hello", proc.stdout)


class NegativeFailClosedTests(unittest.TestCase):
    """negative (-) leg: refusal taxonomy, canaries, artifact shape."""

    def test_refusal_taxonomy_stable(self) -> None:
        """The fail-closed shapes keep their classes and sites: unknown
        labels (``foreign``), misshapen arities (``primop-arity``),
        null/out-of-range C sizes (deterministic throw or null-address
        path, never silent miscompile)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('has "unsupported foreign operation" = "foreign"',
                      text)
        self.assertIn('has "primop arity mismatch: " = "primop-arity"',
                      text)
        self.assertGreaterEqual(
            len(re.findall(r'throwL \("primop arity mismatch', text)), 8)
        self.assertGreaterEqual(
            len(re.findall(r'throwL \("unsupported foreign operation',
                           text)), 1)
        for frag in (" of null address", "memmove: size out of range",
                     "null-address path", "Bounds guard for a size"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_negative_canaries_present(self) -> None:
        """The sim negatives (null ``memcpy``, OOB read), the four
        lowering refusals, and the truncated-assembly refusal exist in
        the leg."""
        text = CHECK.read_text(encoding="utf-8")
        for name in ("mcNullMemcpy", "mcOobRead",
                     "mc_nullMemcpy", "mc_oobRead",
                     "mcWfcAbort", "mc_wfcAbort", "mcMvar", "mc_mvar"):
            with self.subTest(name=name):
                self.assertIn(name, text)
        for name in ("unknown-label", "malloc-arity",
                     "safe-free", "memcpy-reps"):
            with self.subTest(neg=name):
                self.assertIn(f'("{name}", "foreign"', text)
        self.assertIn('("wfc-body", "higher-order"', text)
        self.assertIn("BS.take 64", text)
        self.assertIn('"corrupt dll accepted"', text)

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

