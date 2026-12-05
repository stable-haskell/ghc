#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend WasmGC triad: mb-wasmgc-tier11-b3.

Slice overview: six general-purpose, workload-blind B11 linear-pass
optimizations across the owned WasmGC slices (no benchmark names,
no new flags, no hand-coded kernels):

* ``WasmGcAbiImport``: ``validateExportsB11`` -- single-pass
  export validation over a ``Set`` of seen names,
  ``lookupSigB11`` -- single recursive type-index descent,
  ``checkWasiEnvelopeB11`` -- WASI gating with an explicit
  Preview 2 contract loop and no intermediate list;
* ``WasmGcBinaryWriter``: ``dedupeFuncTypesB11`` -- single-pass
  signature compaction over an encoding-keyed ``Map``,
  ``assignImportTypesB11`` -- single-pass import resolution over
  a seeded encoding map, ``remapFuncTypeIdxB11`` -- the same
  fail-closed remap contract;
* ``WasmGcCallbackTable``: ``canonSigsB11`` /
  ``canonCallbackTableB11`` -- single-pass signature and table
  packing over encoding/position maps;
* ``WasmGcArraySimd``: ``checkPrimopTableB11`` -- single-pass
  table admission over a ``Set`` of spellings,
  ``canonVecTableB11`` -- single-pass descriptor compaction;
* ``WasmGcExnDispatch``: ``coalesceCatchesB11`` /
  ``canonCastArmsB11`` / ``canonCastDispatchB11`` /
  ``canonTryTableB11`` -- single-pass catch/arm canonicalization
  over canonical keys;
* ``WasmGcHeapLowering``: ``heapSupersClosureB11`` /
  ``isHeapSubtypeB11`` / ``checkAcyclicB11`` -- single-pass graph
  traversals over an indexed table, ``collectTailSitesB11`` --
  accumulator tail-site census, ``censusLocalUsesB11`` /
  ``trimDeadTailLocalsB11`` -- single-pass local-use census;
* ``WasmGcJsStringBuiltins``: ``jsStringImportsB11`` /
  ``lookupBuiltinB11`` -- fused single-pass import table and
  short-circuiting lookup;
* ``WasmGcMultiLinker``: ``mergeMstgModulesB11`` -- fused
  single-fold Lib+App merge (one family traversal instead of
  five ``concatMap`` passes);
* ``WasmGcRtsSafepoint``: ``sortSlotsB11`` / ``sortPollsB11`` /
  ``sortFramesB11`` -- merge sorts replacing insertion sorts,
  ``canonLiveSlotsB11`` / ``canonSafepointTableB11`` -- one sort
  per vector, ``checkLoopPollsB11`` / ``checkEphemeronStepB11`` /
  ``checkFinalizerGraphB11`` -- indexed single-pass edge checks;
* ``WasmGcVerifier``: ``declaredSupersB11`` /
  ``checkCoverageB11`` / ``importTypeIdxsB11`` -- indexed
  single-pass supertype, coverage, and import-type passes.

Owned paths (this test plus)::

    native-hs/wasmgc/WasmGcAbiImport.hs
    native-hs/wasmgc/WasmGcArraySimd.hs
    native-hs/wasmgc/WasmGcBinaryWriter.hs
    native-hs/wasmgc/WasmGcCallbackTable.hs
    native-hs/wasmgc/WasmGcExnDispatch.hs
    native-hs/wasmgc/WasmGcHeapLowering.hs
    native-hs/wasmgc/WasmGcJsStringBuiltins.hs
    native-hs/wasmgc/WasmGcMultiLinker.hs
    native-hs/wasmgc/WasmGcRtsSafepoint.hs
    native-hs/wasmgc/WasmGcVerifier.hs
    native-hs/wasmgc/MbWasmgcTier11B3Check.hs
    tests/bench/test_mb_wasmgc_tier11_b3_triad.py

Run::

    python3 -m unittest tests.bench.test_mb_wasmgc_tier11_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``mb-wasmgc-tier11-b3-check`` binary with the strict warning set
(``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints
-Wmissing-export-lists``) and runs it, asserting the exact triad
tally, zero ``FAIL`` lines, and the independent-oracle lines
(``wasm-tools validate`` + ``wasmtime compile`` over the exn-probe
and array/simd probe binaries when the validators resolve, honest
``SKIP`` otherwise). A second leg rebuilds the two pre-existing
checks covering the most-edited slices (writer, heap) and asserts
their tallies stay exact -- ``1223`` writer assertions at ``0``
failures and ``25/25`` heap passes. The heap probe stays on the
internal verifiers: pre-existing external validators reject its
``br_on_cast`` chains (the owning heap check reports the same
``INFO`` rejection at HEAD).
``scripts/audit_flag_sprawl.py --check`` introduces zero new flags
(the registry drift it reports tree-wide pre-exists this slice; see
the slice report).
"""

from __future__ import annotations

import glob
import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from shutil import which

REPO = Path(__file__).resolve().parents[2]
WASMGHC = REPO / "native-hs" / "wasmgc"
ABI_SRC = WASMGHC / "WasmGcAbiImport.hs"
SIMD_SRC = WASMGHC / "WasmGcArraySimd.hs"
WRITER_SRC = WASMGHC / "WasmGcBinaryWriter.hs"
CALLBACK_SRC = WASMGHC / "WasmGcCallbackTable.hs"
EXN_SRC = WASMGHC / "WasmGcExnDispatch.hs"
HEAP_SRC = WASMGHC / "WasmGcHeapLowering.hs"
JSSTR_SRC = WASMGHC / "WasmGcJsStringBuiltins.hs"
LINKER_SRC = WASMGHC / "WasmGcMultiLinker.hs"
SAFEPOINT_SRC = WASMGHC / "WasmGcRtsSafepoint.hs"
VERIFIER_SRC = WASMGHC / "WasmGcVerifier.hs"
CHECK = WASMGHC / "MbWasmgcTier11B3Check.hs"
EDITED = [ABI_SRC, SIMD_SRC, WRITER_SRC, CALLBACK_SRC, EXN_SRC,
          HEAP_SRC, JSSTR_SRC, LINKER_SRC, SAFEPOINT_SRC,
          VERIFIER_SRC, CHECK]
NEW_NOTES = [
    "B11 linear ABI boundary validation",
    "B11 linear type compaction and import resolution",
    "B11 linear callback table packing",
    "B11 linear primop and vector table validation",
    "B11 linear dispatch canonicalization",
    "B11 linear heap graph traversals",
    "B11 linear body census",
    "B11 linear local-use census",
    "B11 fused js-string import table",
    "B11 fused module merge",
    "B11 linear safepoint canonicalization",
    "B11 linear verifier indexes",
]
MARKERS = {
    str(ABI_SRC): ["validateExportsB11", "lookupSigB11",
                   "checkWasiEnvelopeB11"],
    str(SIMD_SRC): ["checkPrimopTableB11", "canonVecTableB11"],
    str(WRITER_SRC): ["dedupeFuncTypesB11", "remapFuncTypeIdxB11",
                      "assignImportTypesB11"],
    str(CALLBACK_SRC): ["canonSigsB11", "canonCallbackTableB11"],
    str(EXN_SRC): ["coalesceCatchesB11", "canonCastArmsB11",
                   "canonCastDispatchB11", "canonTryTableB11"],
    str(HEAP_SRC): ["heapSupersClosureB11", "isHeapSubtypeB11",
                    "checkAcyclicB11", "collectTailSitesB11",
                    "censusLocalUsesB11", "trimDeadTailLocalsB11"],
    str(JSSTR_SRC): ["jsStringImportsB11", "lookupBuiltinB11"],
    str(LINKER_SRC): ["mergeMstgModulesB11"],
    str(SAFEPOINT_SRC): ["sortSlotsB11", "sortPollsB11",
                         "sortFramesB11", "canonLiveSlotsB11",
                         "canonSafepointTableB11",
                         "checkLoopPollsB11",
                         "checkEphemeronStepB11",
                         "checkFinalizerGraphB11"],
    str(VERIFIER_SRC): ["declaredSupersB11", "checkCoverageB11",
                        "importTypeIdxsB11"],
}
#: Slice commit subject prefix (safe ``git log`` resolution; the
#: scope leg skips honestly before the commit exists, never falling
#: back to ``git status``).
SLICE_PREFIX = "mb-wasmgc-tier11-b3:"
#: Files this slice may touch (the ten implementation modules plus
#: the slice check plus this triad test).
OWNED = {
    "native-hs/wasmgc/WasmGcAbiImport.hs",
    "native-hs/wasmgc/WasmGcArraySimd.hs",
    "native-hs/wasmgc/WasmGcBinaryWriter.hs",
    "native-hs/wasmgc/WasmGcCallbackTable.hs",
    "native-hs/wasmgc/WasmGcExnDispatch.hs",
    "native-hs/wasmgc/WasmGcHeapLowering.hs",
    "native-hs/wasmgc/WasmGcJsStringBuiltins.hs",
    "native-hs/wasmgc/WasmGcMultiLinker.hs",
    "native-hs/wasmgc/WasmGcRtsSafepoint.hs",
    "native-hs/wasmgc/WasmGcVerifier.hs",
    "native-hs/wasmgc/MbWasmgcTier11B3Check.hs",
    "tests/bench/test_mb_wasmgc_tier11_b3_triad.py",
}
#: Exact gate tally pinned by the slice check binary.
GATE_TALLY = (
    "Pass: mb-wasmgc-tier11-b3 -- regressions=11 positives=11 negatives=8"
)
#: Quoted benchmark/workload ids that must never appear as code
#: literals on the lowering path (INV-QUAL-006).
FORBIDDEN_QUOTED = re.compile(
    r'"(?:fib|tak|sieve|nqueens|queens|spectral|fannkuch|nbody|'
    r'binarytrees|mandelbrot|pidigits|regexdna|revcomp|'
    r'chameneos|meteor|threadring|nqueens|tail-sum|primes|'
    r'word-bitops|carry-overflow|bytearray-compare-copy|fib-heap|'
    r'mvar-pingpong|atomic-primops-cas|stm-contended-bank|'
    r'thread-enumerate|exception-catch-unwind|ffi-downcall-upcall)"'
)
STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities",
    "-Wredundant-constraints", "-Wmissing-export-lists",
]


def find_pinned_ghc() -> str | None:
    """Resolve a GHC 9.14 (``PATH`` first, then ghcup, then Nix)."""
    candidates: list[str] = []
    found = which("ghc")
    if found:
        candidates.append(found)
    ghcup = Path.home() / ".ghcup" / "bin" / "ghc"
    if ghcup.is_file():
        candidates.append(str(ghcup))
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


def find_validator(tool: str) -> str | None:
    """Resolve ``wasmtime``/``wasm-tools`` (``PATH``, then Nix store)."""
    found = which(tool)
    if found:
        return found
    for candidate in sorted(
            glob.glob(f"/nix/store/*-{tool}-*/bin/{tool}")):
        if Path(candidate).is_file():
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
    absent (callers skip honestly; never ``git status``)."""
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


def pre_change_source(rel: str, marker: str) -> str | None:
    """Pre-change bytes of a tracked file (parent of the oldest commit
    that changed ``marker``'s count), or None pre-commit."""
    try:
        log = subprocess.run(
            ["git", "log", "--reverse", "--format=%P",
             "-S", marker, "--", rel],
            capture_output=True, text=True, timeout=120, cwd=str(REPO))
    except (OSError, subprocess.TimeoutExpired):
        return None
    parents = (log.stdout or "").strip().split()
    if not parents or not slice_rev():
        return None
    try:
        show = subprocess.run(
            ["git", "show", f"{parents[0]}:{rel}"],
            capture_output=True, text=True, timeout=120,
            cwd=str(REPO))
    except (OSError, subprocess.TimeoutExpired):
        return None
    if show.returncode != 0:
        return None
    return show.stdout


def compile_check(src: Path, work: Path, tag: str,
                  extra_flags: list[str] | None = None,
                  extra_pkgs: list[str] | None = None,
                  extra_inc: list[str] | None = None
                  ) -> tuple[Path, Path]:
    """Build a gate binary (strict warnings, ``-O0``) into ``work``.

    Returns the ``(build.log, check-exe)`` pair. Raises SkipTest when
    no pinned toolchain exists, AssertionError when the present
    toolchain fails the gate build.
    """
    if PINNED_GHC is None:
        raise unittest.SkipTest("no GHC 9.14 (gate build)")
    log = work / f"{tag}-build.log"
    exe = work / f"{tag}-check"
    cmd = [PINNED_GHC, "--make", "-O0", "-threaded", "-rtsopts",
           "-hide-all-packages", "-package", "base",
           "-package", "bytestring"]
    for pkg in (extra_pkgs or []):
        cmd += ["-package", pkg]
    cmd += extra_flags or []
    for inc in (extra_inc or ["-inative-hs/wasmgc"]):
        cmd.append(inc)
    cmd += ["-main-is", "Main", str(src),
            "-outputdir", str(work / f"{tag}-obj"), "-o", str(exe)]
    try:
        with open(log, "w", encoding="utf-8") as handle:
            proc = subprocess.run(cmd, cwd=REPO, stdout=handle,
                                  stderr=subprocess.STDOUT, text=True,
                                  timeout=1500)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(f"{tag} build timed out: {exc}")
    if proc.returncode != 0 or not exe.is_file():
        raise AssertionError(
            f"{tag} strict-flags build failed:\n"
            + log.read_text(encoding="utf-8")[-4000:])
    return log, exe


def run_gate(exe: Path, work: Path, out_name: str,
             timeout: int = 1800,
             env: dict[str, str] | None = None) -> str:
    """Run a gate binary (``+RTS -M512m -RTS`` heap cap). Exit 0/1 both
    mean "ran to verdicts" (1 = counted failures); anything else is a
    crash. ``env`` adds overrides (e.g. validator paths) onto the
    inherited environment."""
    out = work / out_name
    run_env = dict(os.environ)
    if env:
        run_env.update(env)
    with open(out, "w", encoding="utf-8") as handle:
        proc = subprocess.run([str(exe), "+RTS", "-M512m", "-RTS"],
                              cwd=work, stdout=handle,
                              stderr=subprocess.STDOUT, text=True,
                              timeout=timeout, env=run_env)
    text = out.read_text(encoding="utf-8")
    if proc.returncode not in (0, 1):
        raise AssertionError(
            f"check binary crashed (rc={proc.returncode}):\n{text[-3000:]}")
    return text


class SharedWorkdir:
    """One class-scoped scratch dir per gate class."""

    _tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="mb-wasmgc-tier11-b3-")

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._tmp is not None:
            cls._tmp.cleanup()
            cls._tmp = None
        super().tearDownClass()

    def gate_work(self, *parts: str) -> Path:
        assert self._tmp is not None
        work = Path(self._tmp.name, *parts)
        work.mkdir(parents=True, exist_ok=True)
        return work


class RegressionTier11B3Tests(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present,
    and absent pre-slice."""

    def test_b11_markers_present(self) -> None:
        """Each owned module defines its B11 helpers with exact names."""
        for rel, markers in MARKERS.items():
            text = Path(rel).read_text(encoding="utf-8")
            for marker in markers:
                with self.subTest(path=Path(rel).name, marker=marker):
                    self.assertIn(marker, text)

    def test_b11_notes_present(self) -> None:
        """Each new B11 Note block exists exactly once."""
        for note in NEW_NOTES:
            hits = [p for p in EDITED
                    if f"-- Note [{note}]" in p.read_text(encoding="utf-8")]
            with self.subTest(note=note):
                self.assertEqual(len(hits), 1,
                                 msg=f"Note [{note}] defined in {hits}")

    def test_b11_markers_absent_pre_change(self) -> None:
        """The pre-slice tree has none of the B11 markers (the fix commit
        introduces them). Skips honestly before the slice commits."""
        if not slice_rev():
            self.skipTest("slice uncommitted (no intro commit)")
        for rel, markers in MARKERS.items():
            for marker in markers:
                with self.subTest(path=Path(rel).name, marker=marker):
                    old = pre_change_source(
                        str(Path(rel).relative_to(REPO)), marker)
                    self.assertIsNotNone(old)
                    assert old is not None
                    self.assertNotIn(marker, old)

    def test_slice_commit_scope(self) -> None:
        """The slice commit touches only owned files (safe ``git log``
        resolution; skips pre-commit, never ``git status``)."""
        paths = touched_paths()
        if paths is None:
            self.skipTest("slice uncommitted (no intro commit)")
        assert paths is not None
        for path in paths:
            if not path or path.startswith(".build/") or path == ".build":
                continue
            if path.endswith("/"):
                continue
            with self.subTest(path=path):
                self.assertIn(path, OWNED,
                              msg=f"unowned file touched: {path}")


class StructuralPositiveTests(unittest.TestCase):
    """positive (+) leg, unconditional: B11 shapes hold in source."""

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
                    if re.match(r"\s+in\s*$", rest) and i + 1 < len(lines) \
                            and re.match(r"^\s*--\s+'[A-Z]", lines[i + 1]):
                        continue
                    if not rest.strip() and i + 1 < len(lines) \
                            and re.match(r"^\s*--\s+in\s+'[A-Z]",
                                         lines[i + 1]):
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
        """No orphan definitions: each new slice Note is defined once
        and has at least one inbound ``See`` reference."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        seen = [ref for _, ref in refs]
        for note in NEW_NOTES:
            with self.subTest(note=note):
                self.assertIn(note, union)
                self.assertIn(note, seen)

    def test_no_benchmark_name_special_casing(self) -> None:
        """Zero benchmark-name special-casing (INV-QUAL-006): no triad
        benchmark id appears as a code literal in the owned files."""
        for path in EDITED:
            with self.subTest(path=path.name):
                hits = FORBIDDEN_QUOTED.findall(
                    path.read_text(encoding="utf-8"))
                self.assertEqual(hits, [],
                                 msg=f"benchmark literals in {path.name}: "
                                 f"{hits[:5]}")

    def test_no_new_flags(self) -> None:
        """Zero new flags: the slice adds no flag surface.

        The tree-wide ``--check`` gate is red at HEAD for unrelated
        pre-existing registry drift (the identical Tier-10 leg fails
        the same way), so this leg scopes the requirement to the
        slice itself: it runs the mandated audit and asserts none of
        its problems reference the owned files, and it scans the
        owned files for flag-surface tokens directly.
        """
        out = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"),
             "--check"],
            cwd=REPO, capture_output=True, text=True, timeout=120)
        report = (out.stdout or "") + (out.stderr or "")
        owned_names = [Path(rel).name for rel in OWNED]
        hits = [name for name in owned_names if name in report]
        self.assertEqual(hits, [],
                         msg=f"audit problems reference owned files: {hits}")
        flag_tokens = re.compile(r"ghcjvm\.|GHC_JVM_")
        for path in EDITED:
            with self.subTest(path=path.name):
                found = flag_tokens.findall(
                    path.read_text(encoding="utf-8"))
                self.assertEqual(found, [],
                                 msg=f"flag surface in {path.name}: "
                                 f"{found[:5]}")


class LiveSliceGateTests(SharedWorkdir, unittest.TestCase):
    """Scope: the ``mb-wasmgc-tier11-b3-check`` binary, strict warning
    flags build, ``+RTS -M512m -RTS``."""

    SLICE_INC = ["-inative-hs/wasmgc", "-inative-hs/mstg",
                 "-inative-hs/jstg"]
    SLICE_PKGS = ["containers", "directory", "filepath", "process"]
    PROBES = ("exn-probe", "simd-probe")

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._tmp.name, "slice-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(
            CHECK, cls.work, "t11b3", extra_flags=STRICT_FLAGS,
            extra_pkgs=cls.SLICE_PKGS, extra_inc=cls.SLICE_INC)
        validator_path = os.environ.get("PATH", "")
        for tool in ("wasm-tools", "wasmtime"):
            found = find_validator(tool)
            if found is not None:
                bindir = str(Path(found).parent)
                if bindir not in validator_path:
                    validator_path = bindir + os.pathsep + validator_path
        cls.gate_out = run_gate(cls.exe, cls.work, "t11b3-check.out",
                                env={"PATH": validator_path})
        cls.wasmtime = find_validator("wasmtime")
        cls.wasm_tools = find_validator("wasm-tools")

    def test_build_is_warning_clean(self) -> None:
        """The slice gate source builds clean under the strict set."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_tier11_b3_leg_passes(self) -> None:
        """The slice leg passes with the exact triad counts."""
        self.assertIn(GATE_TALLY, self.gate_out)

    def test_no_fail_lines(self) -> None:
        """Zero ``FAIL`` lines anywhere in the gate output."""
        fails = [ln for ln in self.gate_out.splitlines()
                 if ln.startswith("FAIL")]
        self.assertEqual(fails, [],
                         msg=f"gate failures: {fails[:10]}")

    def test_independent_validation(self) -> None:
        """INV-QUAL-002: ``wasm-tools validate`` passes over the
        exn-probe and array/simd probe binaries when the validator
        resolves, honest ``SKIP`` otherwise. The heap probe stays
        on the internal verifiers (pre-existing external rejection
        of its ``br_on_cast`` chains, INFO-reported by the owning
        heap check at HEAD)."""
        for probe in self.PROBES:
            with self.subTest(probe=probe):
                if self.wasm_tools is None:
                    self.assertIn(f"SKIP oracle/validate/{probe}",
                                  self.gate_out)
                else:
                    self.assertIn(f"PASS oracle/validate/{probe}",
                                  self.gate_out)

    def test_independent_compilation(self) -> None:
        """INV-QUAL-002: ``wasmtime compile`` passes over the
        exn-probe and array/simd probe binaries when the compiler
        resolves, honest ``SKIP`` otherwise."""
        for probe in self.PROBES:
            with self.subTest(probe=probe):
                if self.wasmtime is None:
                    self.assertIn(f"SKIP oracle/compile/{probe}",
                                  self.gate_out)
                else:
                    self.assertIn(f"PASS oracle/compile/{probe}",
                                  self.gate_out)


class LiveFullGateNoRegressionTests(SharedWorkdir, unittest.TestCase):
    """Scope: the two pre-existing checks covering the most-edited
    slices (writer, heap), ``-Wall -Werror`` builds,
    ``+RTS -M512m -RTS``."""

    FULL_CHECKS = {
        "writer": "WasmGcWriterCheck.hs",
        "heap": "WasmGcHeapCheck.hs",
    }
    FULL_PKGS = ["containers", "directory", "filepath", "process"]
    FULL_INC = ["-inative-hs/wasmgc", "-inative-hs/mstg",
                "-inative-hs/jstg"]
    PASS_LINES = {
        "writer": "WasmGcWriterCheck: 1223 assertions, 0 failures",
        "heap": "gc-heap: 25/25 passed",
    }

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.outs: dict[str, str] = {}
        for tag, name in cls.FULL_CHECKS.items():
            work = Path(cls._tmp.name, f"full-{tag}")
            work.mkdir(parents=True, exist_ok=True)
            _log, exe = compile_check(
                WASMGHC / name, work, f"full-{tag}",
                extra_flags=["-Wall", "-Werror"],
                extra_pkgs=cls.FULL_PKGS,
                extra_inc=cls.FULL_INC)
            validator_path = os.environ.get("PATH", "")
            for tool in ("wasm-tools", "wasmtime"):
                found = find_validator(tool)
                if found is not None:
                    bindir = str(Path(found).parent)
                    if bindir not in validator_path:
                        validator_path = bindir + os.pathsep + validator_path
            cls.outs[tag] = run_gate(exe, work, f"full-{tag}.out",
                                     env={"PATH": validator_path})

    def test_full_gates_still_pass(self) -> None:
        """No new failures in any pre-existing leg (the slice is
        additive: identical emission, linear-only passes)."""
        for tag in self.FULL_CHECKS:
            with self.subTest(check=tag):
                out = self.outs[tag]
                fails = [ln for ln in out.splitlines()
                         if ln.startswith("FAIL")]
                self.assertEqual(fails, [],
                                 msg=f"new failures in {tag}: {fails[:10]}")
                self.assertIn(self.PASS_LINES[tag], out)


class NegativeFailClosedTests(unittest.TestCase):
    """negative (-) leg: refusal taxonomy pinned in source."""

    def test_fail_closed_prefixes_stable(self) -> None:
        """Each owned slice keeps refusing with its own prefix."""
        cases = [
            (ABI_SRC, "abi-import:"),
            (SIMD_SRC, "array-simd:"),
            (CALLBACK_SRC, "callback-table:"),
            (EXN_SRC, "exn-dispatch:"),
            (HEAP_SRC, "heap-lowering:"),
            (SAFEPOINT_SRC, "rts-safepoint:"),
            (JSSTR_SRC, "wasm-js-string:"),
            (LINKER_SRC, "refuse-wasmlink:"),
        ]
        for path, prefix in cases:
            with self.subTest(path=path.name):
                text = path.read_text(encoding="utf-8")
                self.assertIn(f'"{prefix}', text)

    def test_negative_canaries_present(self) -> None:
        """The new fail-closed shapes exist in the slice leg."""
        text = CHECK.read_text(encoding="utf-8")
        for name in ("b11-neg-abi", "b11-neg-remap",
                     "b11-neg-callback", "b11-neg-cycle",
                     "b11-neg-ephemeron", "b11-neg-live",
                     "b11-neg-coverage", "b11-neg-jsstring"):
            with self.subTest(neg=name):
                self.assertIn(f'"{name}"', text)


if __name__ == "__main__":
    unittest.main()

