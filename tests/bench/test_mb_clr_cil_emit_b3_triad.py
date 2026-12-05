"""P0 mstg-multibackend CLR triad: CIL emitter B3 packing & peephole.

Deduplicates CIL signature blobs and constant metadata entries with
fail-closed deterministic ordering and exact roundtrip verification,
simplifies redundant branch/cast/box sequences, and canonicalizes
FFI marshaling stubs.

Owned paths (this test plus)::

    native-hs/clr/CilAst.hs
    native-hs/clr/CilBlobSig.hs
    native-hs/clr/CilDllWriter.hs
    native-hs/clr/JstgToCil.hs
    native-hs/clr/ClrFfiLowering.hs
    native-hs/clr/MbClrCilEmitB3Check.hs
    tests/bench/test_mb_clr_cil_emit_b3_triad.py

Slice overview: the CLR backend packs repeated CIL signature blobs
before heap interning (first-occurrence order for method/field
blobs, sorted canonical order for the row-order-free
``TypeSpec``/``StandAloneSig`` tables), proves every signature shape
round-trips exactly, peepholes redundant CIL (``nop``,
``dup``/``pop``, doubled ``conv``, ``box``/``unbox.any``
round-trips, branches to the next label), and canonicalizes FFI
marshaling stubs (deterministic note order, stub dedup, fail-closed
``void`` argument refusal).

Run::

    python3 -m unittest tests.bench.test_mb_clr_cil_emit_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``mb-clr-cil-emit-b3-check`` binary with ``-Wall -Werror -O0``
and runs it, asserting the exact triad tally. A second leg rebuilds
the FULL ``cil-writer-check`` binary and asserts the pre-existing
known-failing set is unchanged (no regressions from the packing or
peephole). Live ``dotnet`` legs need the pinned GHC 9.14 frontend, a
fresh ``canonical-multibackend-compile`` (``make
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
BLOBSIG = REPO / "native-hs" / "clr" / "CilBlobSig.hs"
WRITER = REPO / "native-hs" / "clr" / "CilDllWriter.hs"
LOWERER = REPO / "native-hs" / "clr" / "JstgToCil.hs"
FFI = REPO / "native-hs" / "clr" / "ClrFfiLowering.hs"
CHECK = REPO / "native-hs" / "clr" / "MbClrCilEmitB3Check.hs"
EDITED = [BLOBSIG, WRITER, LOWERER, FFI, CHECK]
NEW_NOTES = ["B3 Blob Dedup", "B3 Signature Packing", "B3 CIL Peephole",
             "B3 Canonical FFI Stubs"]
COMPILER = REPO / ".build" / "native-cli" / "bin" / \
    "canonical-multibackend-compile"
#: Files embedded in the driver binary (the leg-only check files ship
#: in their own binaries, not the driver, so they are excluded from
#: the driver freshness guard).
DRIVER_SOURCES = [BLOBSIG, WRITER, LOWERER, FFI]
#: Legs failing identically on the pre-slice baseline (established on
#: the stashed tree; out of scope for this slice).
KNOWN_FAILING = frozenset({
    "end-to-end", "combined-evaldll", "foreign-clock", "phase2b-kernels",
})
#: Slice commit subject prefix (safe ``git log`` resolution; falls
#: back to ``git status`` only when the commit is absent, e.g. running
#: the test before committing).
SLICE_PREFIX = "mb-clr-cil-emit-b3:"
#: Files this slice may touch (the six implementation/check files
#: plus this triad test).
OWNED = {
    "native-hs/clr/CilAst.hs",
    "native-hs/clr/CilBlobSig.hs",
    "native-hs/clr/CilDllWriter.hs",
    "native-hs/clr/JstgToCil.hs",
    "native-hs/clr/ClrFfiLowering.hs",
    "native-hs/clr/MbClrCilEmitB3Check.hs",
    "tests/bench/test_mb_clr_cil_emit_b3_triad.py",
}
#: Files this lane must never touch (owned by the sibling AOT lane).
FORBIDDEN = {
    "native-hs/clr/ClrIlcPipeline.hs",
    "native-hs/clr/ClrLiveRunner.hs",
    "native-hs/clr/ClrTargetInfo.hs",
    "native-hs/clr/ClrTelemetryProfiler.hs",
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
           "-inative-hs/mstg", "-inative-hs/codegen",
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
            prefix="mb-clr-cil-emit-b3-")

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


class RegressionCilEmitB3Tests(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present."""

    def test_blob_packing_present(self) -> None:
        """Blob dedup and roundtrip proofs exist with exact shapes."""
        text = BLOBSIG.read_text(encoding="utf-8")
        for frag in ("dedupBlobsB3 :: [[Word8]] -> [[Word8]]",
                     "canonicalBlobsB3 :: [[Word8]] -> [[Word8]]",
                     "blobSavingsB3 :: [[Word8]] -> Int",
                     "verifyTypeSigRoundtrip",
                     "verifyMethodSigRoundtrip",
                     "verifyFieldSigRoundtrip",
                     "verifyLocalSigRoundtrip",
                     "Note [B3 Blob Dedup]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_writer_packing_present(self) -> None:
        """The writer packs blob tables through the B3 wrappers."""
        text = WRITER.read_text(encoding="utf-8")
        for frag in ("compactBlobTableB3 :: [[Word8]] -> [[Word8]]",
                     "canonicalBlobTableB3 :: [[Word8]] -> [[Word8]]",
                     "blobDedupSavingsB3 :: [[Word8]] -> Int",
                     "compactBlobTableB3 methodSigBlobs",
                     "canonicalBlobTableB3 typeSpecBlobs",
                     "Note [B3 Signature Packing]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_peephole_present(self) -> None:
        """The B3 peephole exists with its exact rule set."""
        text = LOWERER.read_text(encoding="utf-8")
        for frag in ("peepholeB3 :: [CilInstr] -> [CilInstr]",
                     "peepholeMethodB3 :: CilMethod -> CilMethod",
                     "peepholeAssemblyB3 :: CilAssembly -> CilAssembly",
                     "peepholeSavingsB3 :: [CilInstr] -> [CilInstr] -> Int",
                     "(IDup : IPop : rest)",
                     "(IBox t1 : IUnboxAny t2 : rest)",
                     "Note [B3 CIL Peephole]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_ffi_canonical_present(self) -> None:
        """Canonical FFI stubs exist with exact shapes."""
        text = FFI.read_text(encoding="utf-8")
        for frag in ("stubKeyB3 :: FfiLowered -> (String, String, Bool, Bool, Bool)",  # noqa: E501
                     "dedupStubsB3 :: [FfiLowered] -> [FfiLowered]",
                     "canonicalLoweredB3 :: FfiLowered -> FfiLowered",
                     "checkFfiModeB3 :: FfiMode -> Either String FfiMode",
                     "refuses void FFI argument",
                     "Note [B3 Canonical FFI Stubs]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_slice_leg_present(self) -> None:
        """The in-tree ``mb-clr-cil-emit-b3`` legs exist with the exact
        triad counts (25 blob + 12 writer + 16 FFI = 53 asserts)."""
        text = CHECK.read_text(encoding="utf-8")
        for frag in ("mb-clr-cil-emit-b3-blob",
                     "mb-clr-cil-emit-b3-writer",
                     "mb-clr-cil-emit-b3-ffi",
                     "expectedAsserts = 25 + 12 + 16",
                     '"Redundant42"',
                     '"truncated-refused"',
                     '"void-arg-downcall-refused"'):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_slice_commit_scope(self) -> None:
        """The slice commit (or, pre-commit, the working tree) touches
        only owned files, never the sibling AOT lane (safe ``git log``
        resolution, zero bare ``git status`` when the commit exists)."""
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
                self.assertNotIn(path, FORBIDDEN,
                                 msg=f"sibling-lane file touched: {path}")

    def test_no_sibling_lane_edits(self) -> None:
        """The sibling AOT-lane files are byte-identical to HEAD."""
        try:
            proc = subprocess.run(
                ["git", "diff", "--name-only", "HEAD", "--",
                 "native-hs/clr/ClrIlcPipeline.hs",
                 "native-hs/clr/ClrLiveRunner.hs",
                 "native-hs/clr/ClrTargetInfo.hs",
                 "native-hs/clr/ClrTelemetryProfiler.hs"],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            self.skipTest("git unavailable")
        if proc.returncode != 0:
            self.skipTest("git diff unavailable")
        self.assertEqual(proc.stdout.strip(), "",
                         msg=f"sibling-lane diff:\n{proc.stdout.strip()}")

    @staticmethod
    def _added_lines(path: Path) -> list[str]:
        """Lines this slice adds: the ``+`` hunk lines for tracked
        files, the whole file for the new (untracked) check/test.
        Pre-existing ``_ ->`` in untouched hunks is out of scope."""
        try:
            proc = subprocess.run(
                ["git", "diff", "-U0", "--", str(path)],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            return []
        if proc.returncode != 0:
            return []
        added = [ln[1:] for ln in proc.stdout.splitlines()
                 if ln.startswith("+") and not ln.startswith("+++")]
        if not added and path.is_file():
            try:
                proc = subprocess.run(
                    ["git", "status", "--porcelain=v1", "--", str(path)],
                    cwd=REPO, capture_output=True, text=True,
                    timeout=60)
            except (OSError, subprocess.TimeoutExpired):
                return []
            if proc.stdout.strip().startswith("??"):
                return path.read_text(encoding="utf-8").splitlines()
        return added

    def test_zero_partials_and_wildcards(self) -> None:
        """No partial Prelude names and no catch-all ``_ ->`` on the
        lines this slice adds (pre-existing wildcards in untouched
        hunks are out of scope)."""
        partials = (r"\bhead\b", r"\btail\b", r"\binit\b", r"\blast\b",
                    r"\bfromJust\b", r"!!", r"\bread\b")
        for path in EDITED:
            added = self._added_lines(path)
            with self.subTest(path=path.name):
                for frag in partials:
                    hits = [ln for ln in added
                            if re.search(
                                frag, re.sub(r'"[^"]*"', '""', ln))]
                    self.assertEqual(hits, [],
                                     msg=f"partial {frag!r} in {path.name}")
                hits = [ln for ln in added
                        if re.match(r"^\s*_ ->", ln)]
                self.assertEqual(hits, [],
                                 msg=f"catch-all wildcard in {path.name}")


class StructuralPositiveTests(unittest.TestCase):
    """positive (+) leg, unconditional: CIL shapes hold in source."""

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
    """Scope: the ``mb-clr-cil-emit-b3-check`` binary,
    ``-Wall -Werror -O0`` build, ``+RTS -M512m -RTS``."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "slice-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(CHECK, cls.work, "cilemitb3")
        cls.gate_out = run_gate(cls.exe, cls.work, "cilemitb3-check.out")

    def test_build_is_warning_clean(self) -> None:
        """The slice gate source builds clean under ``-Wall -Werror``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_blob_leg_passes(self) -> None:
        """The blob-packing leg passes with exact counts (25 asserts)."""
        self.assertIn(
            "Pass: mb-clr-cil-emit-b3-blob -- asserts=25 failed=0",
            self.gate_out)

    def test_writer_leg_passes(self) -> None:
        """The writer/verify leg passes with exact counts (12)."""
        self.assertIn(
            "Pass: mb-clr-cil-emit-b3-writer -- asserts=12 failed=0",
            self.gate_out)

    def test_ffi_leg_passes(self) -> None:
        """The FFI canonicalization leg passes (16 asserts)."""
        self.assertIn(
            "Pass: mb-clr-cil-emit-b3-ffi -- asserts=16 failed=0",
            self.gate_out)

    def test_tally_exact(self) -> None:
        """The full tally is exact (53 asserts, zero failures)."""
        self.assertIn("tally: asserts=53 failed=0", self.gate_out)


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


class LiveAotOptRetainedTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: retained ``mb-clr-aot-opt-b3-check`` binary (sibling
    AOT lane untouched), ``-Wall -Werror -O0`` build."""

    RETAINED = REPO / "native-hs" / "clr" / "MbClrAotOptB3Check.hs"

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "retained-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(cls.RETAINED, cls.work,
                                         "retained")
        cls.gate_out = run_gate(cls.exe, cls.work, "retained-check.out")

    def test_build_is_warning_clean(self) -> None:
        """The retained gate source builds clean under ``-Wall``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_retained_leg_passes(self) -> None:
        """The retained AOT-opt leg still passes after this slice."""
        self.assertNotIn("FAIL", self.gate_out,
                         msg=f"retained failures:\n{self.gate_out[-2000:]}")


if __name__ == "__main__":
    unittest.main()
