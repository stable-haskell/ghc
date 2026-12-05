"""P0 mstg-multibackend CLR triad: CIL/PE emission & FFI lowering (tier6-b3).

Deduplicates blob signatures/TypeRefs/MemberRefs up front in
``CilDllWriter.buildModel`` (byte-identical output, denser heaps, less
interning work on large assemblies), fixes the interop title-parent
fixpoint between ``collectRefs`` and ``buildModel`` (assemblies whose
only framework references come from ``SuppressGCTransition`` /
``UnmanagedCallersOnly`` attributes previously failed model building
with ``unlinked memberref parent``), streamlines P/Invoke marshalling
in ``ClrFfiLowering`` behind the shared total ``ffiPrimCil`` /
``ffiCalliSig`` rendering plus the ``isLeafDowncall`` leaf predicate,
fails empty entry points/libraries closed at lowering time, and refuses
degenerate zero-argument ``GENERICINST`` blobs on decode.

Owned paths (this test plus)::

    native-hs/clr/ClrFfiLowering.hs
    native-hs/clr/CilDllWriter.hs
    native-hs/clr/CilBlobSig.hs
    native-hs/clr/MbClrTier6B3Check.hs
    tests/bench/test_mb_clr_tier6_b3_triad.py

Slice overview: the CLR backend emits deterministic PE images accepted
by ``PeCliVerifier`` (plus ``ilverify`` / ``dotnet`` when present, via
the full ``cil-writer-check`` live-tools legs) and refuses corrupt
inputs, invalid signatures, and out-of-contract FFI modes
fail-closed.

Run::

    python3 -m unittest tests.bench.test_mb_clr_tier6_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``mb-clr-tier6-b3-check`` binary with ``-Wall -Werror -O0`` and
runs it, asserting the exact four-leg tally. Regression legs rebuild
and rerun ``mb-clr-tier5-b3-check``, ``clr-driver-check`` (which pins
the extended ``ClrFfiLowering`` API), and the FULL
``cil-writer-check`` binary, asserting the pre-existing known-failing
set is unchanged (no regressions from the new lowering or the title
fix). Live ``dotnet`` legs live inside the full gate and skip
honestly otherwise.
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
FFILOWER = REPO / "native-hs" / "clr" / "ClrFfiLowering.hs"
DLLWRITER = REPO / "native-hs" / "clr" / "CilDllWriter.hs"
BLOBSIG = REPO / "native-hs" / "clr" / "CilBlobSig.hs"
CHECK = REPO / "native-hs" / "clr" / "MbClrTier6B3Check.hs"
TIER5_CHECK = REPO / "native-hs" / "clr" / "MbClrTier5B3Check.hs"
DRIVER_CHECK = REPO / "native-hs" / "clr" / "ClrDriverAndFfiCheck.hs"
FULL_CHECK = REPO / "native-hs" / "clr" / "CilDllWriterCheck.hs"
EDITED = [FFILOWER, DLLWRITER, BLOBSIG, CHECK]
NEW_NOTES = ["Interop title parent"]
#: Slice commit subject prefix (safe ``git log`` resolution; falls
#: back to ``git status`` only when the commit is absent, e.g. running
#: the test before committing).
SLICE_PREFIX = "mb-clr-tier6-b3:"
#: Files this slice may touch (the three implementation files, the new
#: slice check, plus this triad test).
OWNED = {
    "native-hs/clr/ClrFfiLowering.hs",
    "native-hs/clr/CilDllWriter.hs",
    "native-hs/clr/CilBlobSig.hs",
    "native-hs/clr/MbClrTier6B3Check.hs",
    "tests/bench/test_mb_clr_tier6_b3_triad.py",
}
#: Legs failing identically on the pre-slice baseline (established on
#: the tier5 slice tree; out of scope for this slice).
KNOWN_FAILING = frozenset({
    "end-to-end", "combined-evaldll", "foreign-clock", "phase2b-kernels",
})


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


def compile_check(src: Path, work: Path, tag: str,
                  extra_includes: tuple[str, ...] = ()) -> tuple[Path, Path]:
    """Build a gate binary (``-Wall -Werror -O0``) into ``work``.

    Returns the ``(build.log, check-exe)`` pair. Raises SkipTest when
    no pinned toolchain exists, AssertionError when the present
    toolchain fails the gate build.
    """
    if PINNED_GHC is None:
        raise unittest.SkipTest("no pinned GHC 9.14 (gate build)")
    log = work / f"{tag}-build.log"
    exe = work / f"{tag}-check"
    includes: list[str] = []
    for inc in ("native-hs/clr", *extra_includes):
        includes += ["-i" + inc]
    cmd = [PINNED_GHC, "--make", "-O0", "-Wall", "-Werror", "-threaded",
           "-rtsopts", "-hide-all-packages", "-package", "base",
           "-package", "bytestring", "-package", "containers",
           "-package", "directory", "-package", "filepath",
           "-package", "process", "-package", "unix", *includes,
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
            prefix="mb-clr-tier6-b3-")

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


class RegressionTier6B3Tests(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present."""

    def test_shared_marshal_map_present(self) -> None:
        """The shared total marshalling map and calli rendering exist
        and the lowering uses them (the old locals are gone)."""
        text = FFILOWER.read_text(encoding="utf-8")
        for frag in ("ffiPrimCil :: FfiPrim -> String",
                     "ffiCalliSig :: [FfiPrim] -> FfiPrim -> String",
                     "isLeafDowncall :: FfiLowered -> Bool",
                     "loweredCalli = ffiCalliSig args ret"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)
        for gone in ("calliFor", "cilPrim "):
            with self.subTest(gone=gone):
                self.assertNotIn(gone, text)

    def test_empty_entry_lib_refusals_present(self) -> None:
        """Empty entry points and empty downcall libraries refuse
        fail-closed at lowering time (the writer would otherwise emit
        an empty ImplMap/ModuleRef name)."""
        text = FFILOWER.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("refuses empty FFI entry point"), 3)
        self.assertIn("refuses empty FFI library", text)

    def test_generic_inst_decode_guard_present(self) -> None:
        """The degenerate zero-argument GENERICINST refuses on decode,
        mirroring the encoder (fail-closed corrupt-signature refusal)."""
        text = BLOBSIG.read_text(encoding="utf-8")
        self.assertEqual(
            text.count("GENERICINST needs at least one argument"), 2)

    def test_blob_dedup_present(self) -> None:
        """Signature blobs are deduplicated up front in the model build
        (byte-identical output, denser heaps)."""
        text = DLLWRITER.read_text(encoding="utf-8")
        self.assertIn("dedup methodSigBlobs ++ dedup fieldSigBlobs", text)

    def test_interop_title_fix_present(self) -> None:
        """The interop title-parent fixpoint exists with its Note, and
        the redundant mscorlib disjunct in supportedExt is gone."""
        text = DLLWRITER.read_text(encoding="utf-8")
        for frag in ("Note [Interop title parent]",
                     "titleAttrFor policy (codeRefs ++ interopAttrs)",
                     "interopAttrs = pinvokeAttrRefs tds ++ ucoAttrRefs tds"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)
        self.assertNotIn("ctrAssembly r == Just mscorlibName", text)

    def test_slice_leg_present(self) -> None:
        """The in-tree ``mb-clr-tier6-b3`` legs exist with the exact
        triad counts (determinism + 15 FFI checks + 8 blob checks +
        4 corrupt refusals)."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in ('"mb-clr-tier6-b3-determinism"',
                    '"mb-clr-tier6-b3-ffi"',
                    '"mb-clr-tier6-b3-blob"',
                    '"mb-clr-tier6-b3-corrupt"'):
            with self.subTest(leg=leg):
                self.assertIn(leg, text)

    def test_spot_goldens_pinned(self) -> None:
        """Spot goldens and canaries (exact refusal shapes, byte-identity
        pins, corrupt-input taxonomy)."""
        text = CHECK.read_text(encoding="utf-8")
        for golden in ('"re-emit diverged"',
                       '"default policy diverged from writeDll"',
                       '"anycpu re-emit diverged"',
                       '"refuses empty FFI entry point"',
                       '"refuses empty FFI library"',
                       '"refuses private GHC RTS symbol"',
                       '"zero-arg GENERICINST accepted: "',
                       '"corrupt input accepted ("',
                       '"truncated"', '"mz-only"'):
            with self.subTest(golden=golden):
                self.assertIn(golden, text)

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
    """positive (+) leg, unconditional: source shapes hold."""

    @staticmethod
    def _same_scope_notes(
    ) -> tuple[dict[str, set[str]], list[tuple[int, str]]]:
        """Note definitions per file plus every in-scope ``See Note``
        reference (same rule as the sibling triads)."""
        defs: dict[str, set[str]] = {}
        refs: list[tuple[int, str]] = []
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
                    refs.append((i + 1,
                                 re.sub(r"\s+", " ", ref.group(1)).strip()))
            defs[str(path)] = file_defs
        return defs, refs

    def test_note_cross_references_resolve(self) -> None:
        """INV-QUAL-004: every in-scope ``See Note`` reference in the
        owned files resolves to a ``Note`` definition."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        self.assertTrue(union, msg="no Note definitions found")
        dangling = [(lineno, ref) for lineno, ref in refs
                    if ref not in union]
        self.assertEqual(dangling, [],
                         msg=f"dangling Note references: {dangling[:5]}")

    def test_new_notes_are_referenced(self) -> None:
        """No orphan definitions: the new slice Note is defined once
        and has inbound ``See`` references."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        seen = [ref for _, ref in refs]
        for note in NEW_NOTES:
            with self.subTest(note=note):
                self.assertIn(note, union)
                self.assertIn(note, seen)
        total_defs = sum(len(v) for v in defs.values())
        self.assertEqual(total_defs, len(NEW_NOTES))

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
    """Scope: the ``mb-clr-tier6-b3-check`` binary,
    ``-Wall -Werror -O0`` build, ``+RTS -M512m -RTS``."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "slice-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(CHECK, cls.work, "t6b3")
        cls.gate_out = run_gate(cls.exe, cls.work, "t6b3-check.out")

    def test_build_is_warning_clean(self) -> None:
        """The slice gate source builds clean under ``-Wall -Werror``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_determinism_leg_passes(self) -> None:
        """Deterministic PE output accepted by the verifier."""
        self.assertIn(
            "Pass: mb-clr-tier6-b3-determinism -- bytes=",
            self.gate_out)
        self.assertIn("anycpuBytes=", self.gate_out)

    def test_ffi_leg_passes(self) -> None:
        """The FFI lowering triad passes with the exact count."""
        self.assertIn(
            "Pass: mb-clr-tier6-b3-ffi -- checks=15",
            self.gate_out)

    def test_blob_leg_passes(self) -> None:
        """The signature blob triad passes with the exact count."""
        self.assertIn(
            "Pass: mb-clr-tier6-b3-blob -- checks=8",
            self.gate_out)

    def test_corrupt_leg_passes(self) -> None:
        """The corrupt-input refusal leg passes with the exact count."""
        self.assertIn(
            "Pass: mb-clr-tier6-b3-corrupt -- checks=4",
            self.gate_out)


class LiveTier5RegressionTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the ``mb-clr-tier5-b3-check`` binary is unaffected by the
    writer/title-attr changes (differential regression guard)."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "t5b3-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(
            TIER5_CHECK, cls.work, "t5b3", ("native-hs/jstg",))
        cls.gate_out = run_gate(cls.exe, cls.work, "t5b3-check.out")

    def test_build_is_warning_clean(self) -> None:
        """The tier5 gate source builds clean under ``-Wall -Werror``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_tier5_b3_leg_passes(self) -> None:
        """The tier5 leg passes with the exact triad counts."""
        self.assertIn(
            "Pass: mb-clr-tier5-b3 "
            "-- simPositives=5 simNegatives=1 lowerNegatives=2",
            self.gate_out)


class LiveDriverGateTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the ``clr-driver-check`` binary pins the extended
    ``ClrFfiLowering`` API (new exports must not break its contract)."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "driver-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(DRIVER_CHECK, cls.work, "drv")
        cls.gate_out = run_gate(cls.exe, cls.work, "drv-check.out")

    def test_build_is_warning_clean(self) -> None:
        """The driver gate source builds clean under ``-Wall -Werror``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_driver_suite_passes(self) -> None:
        """Every driver/FFI assertion passes (no ``FAIL`` lines, the
        pass tally is total)."""
        match = re.search(r"clrdrv-check: (\d+)/(\d+) passed",
                          self.gate_out)
        self.assertIsNotNone(match, msg="no tally line:\n"
                             + self.gate_out[-2000:])
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        fails = re.findall(r"^FAIL: (\S+)", self.gate_out, re.MULTILINE)
        self.assertEqual(fails, [])


class LiveFullGateNoRegressionTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: FULL ``cil-writer-check`` binary run (no leg filter
    exists), ``-Wall -Werror -O0`` build, ``+RTS -M512m -RTS``."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "full-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(
            FULL_CHECK, cls.work, "full", ("native-hs/jstg",))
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


class NegativeFailClosedTests(unittest.TestCase):
    """negative (-) leg: refusal taxonomy, canaries, artifact shape."""

    def test_rts_refusal_taxonomy_stable(self) -> None:
        """Private GHC RTS symbols keep their refusal class."""
        text = FFILOWER.read_text(encoding="utf-8")
        self.assertIn('"refuses private GHC RTS symbol: " ++ entry', text)

    def test_negative_canaries_present(self) -> None:
        """The sim negatives (empty entry/lib, degenerate GENERICINST,
        truncated/empty/garbage DLLs) exist in the leg."""
        text = CHECK.read_text(encoding="utf-8")
        for name in ("empty-entry-downcall", "empty-lib-downcall",
                     "rts-downcall", "zero-arg GENERICINST",
                     "truncated", "mz-only", "garbage"):
            with self.subTest(name=name):
                self.assertIn(name, text)
        for name in ("empty-entry-export", "empty-entry-wrapper"):
            with self.subTest(neg=name):
                self.assertIn(f'expectRefusal "{name}"', text)

    def test_garbage_is_four_kib(self) -> None:
        """The garbage canary is a full 4 KiB image (not a stub)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("BS.replicate 4096 0xAB", text)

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
