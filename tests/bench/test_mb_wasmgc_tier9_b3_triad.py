#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend WasmGC triad: mb-wasmgc-tier9-b3.

Slice overview: six general-purpose, workload-blind B9 WasmGC
pipeline/lowering/encoding optimizations in the owned slices (no
benchmark names, no new flags, no hand-emitted kernels):

* ``WasmGcHeapLowering``: ``dropEmptyBlocksB9`` -- empty-typed
  empty-bodied block/loop elimination, ``foldBrTableB9`` --
  unanimous-target ``br_table``-to-``br`` folding, ``foldTeeDropB9``
  -- ``local.tee``/``drop``-to-``local.set`` folding,
  ``foldConstDropB9`` -- side-effect-free const/``drop`` elimination,
  ``foldDeadStructGetB9`` -- provably-non-null dead struct-load
  elimination with conservative field-range checks,
  ``trimDeadTailLocalsB9`` -- trailing-dead-local trimming without
  renumbering, ``optWasmBodyB9`` / ``optWasmFuncB9`` /
  ``optWasmModuleB9`` -- the composed B9 passes running strictly after
  the B3 folds;
* ``WasmGcBinaryWriter``: ``encInstrAppendB9`` -- the canonical opcode
  table in fully fused difference-list form (no per-instruction
  intermediate list), ``encodeBodyAppendB9`` -- the linear fused body
  driver now backing ``encInstrAppend``/``encodeBodyAppend`` and the
  stock ``encCode`` path byte-identically, ``writeWasmCompactB9`` --
  the checked emission entry point over the fused driver;
* ``WasmGcPipeline``: ``compileE2eProgramB9`` / ``optB9Module`` /
  ``emitB9Binary`` -- the B9 pipeline around the byte-identical stock
  path;
* ``WasmGcSimOracle``: one-token build-wiring repair (a redundant
  identity ``fromIntegral`` on an ``IntMap.Key`` list removed) so the
  slice gate builds under the strict warning set; zero behavior
  change, verified by the unchanged writer/canonical suites.

Owned paths (this test plus)::

    native-hs/wasmgc/WasmGcPipeline.hs
    native-hs/wasmgc/WasmGcBinaryWriter.hs
    native-hs/wasmgc/WasmGcHeapLowering.hs
    native-hs/wasmgc/WasmGcSimOracle.hs
    native-hs/wasmgc/MbWasmgcTier9B3Check.hs
    tests/bench/test_mb_wasmgc_tier9_b3_triad.py

Run::

    python3 -m unittest tests.bench.test_mb_wasmgc_tier9_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``mb-wasmgc-tier9-b3-check`` binary with the strict warning set
(``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints
-Wmissing-export-lists``) and runs it, asserting the exact triad
tally, zero ``FAIL`` lines, and the independent-oracle lines
(``wasm-tools validate`` + ``wasmtime compile`` over the five
canonical B9 end-to-end binaries when the validators resolve, honest
``SKIP`` otherwise). A second leg rebuilds the six pre-existing
checks covering the touched slices (writer, heap, canonical) plus the
Tier-6, Tier-7, and Tier-8 B3 checks and asserts their pass sets are
unchanged -- in particular the writer gate runs with
WASM_TOOLS/WASMTIME provisioned from the Nix store when resolvable
and pins the exact ``1223 assertions, 0 failures`` budget (honest
reduced-budget floor otherwise), and the canonical gate keeps the
``223`` linked-length golden.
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
PIPELINE_SRC = WASMGHC / "WasmGcPipeline.hs"
WRITER_SRC = WASMGHC / "WasmGcBinaryWriter.hs"
HEAP_SRC = WASMGHC / "WasmGcHeapLowering.hs"
SIM_SRC = WASMGHC / "WasmGcSimOracle.hs"
CHECK = WASMGHC / "MbWasmgcTier9B3Check.hs"
EDITED = [PIPELINE_SRC, WRITER_SRC, HEAP_SRC, SIM_SRC, CHECK]
NEW_NOTES = [
    "B9 dead-weight and branch simplification over WasmGC bodies",
    "B9 fused difference-list emission in the WasmGC writer",
    "B9 pipeline over tightened WasmGC bodies",
]
MARKERS = {
    str(PIPELINE_SRC): ["compileE2eProgramB9", "optB9Module",
                        "emitB9Binary"],
    str(WRITER_SRC): ["encInstrAppendB9", "encodeBodyAppendB9",
                      "writeWasmCompactB9"],
    str(HEAP_SRC): ["dropEmptyBlocksB9", "foldBrTableB9",
                    "foldTeeDropB9", "foldConstDropB9",
                    "foldDeadStructGetB9", "trimDeadTailLocalsB9",
                    "optWasmBodyB9", "optWasmFuncB9",
                    "optWasmModuleB9"],
    str(SIM_SRC): ["zip [length (wmImports m) ..]"],
}
#: Slice commit subject prefix (safe ``git log`` resolution; the
#: scope leg skips honestly before the commit exists, never falling
#: back to ``git status``).
SLICE_PREFIX = "mb-wasmgc-tier9-b3:"
#: Files this slice may touch (the four implementation modules plus
#: the slice check plus this triad test).
OWNED = {
    "native-hs/wasmgc/WasmGcPipeline.hs",
    "native-hs/wasmgc/WasmGcBinaryWriter.hs",
    "native-hs/wasmgc/WasmGcHeapLowering.hs",
    "native-hs/wasmgc/WasmGcSimOracle.hs",
    "native-hs/wasmgc/MbWasmgcTier9B3Check.hs",
    "tests/bench/test_mb_wasmgc_tier9_b3_triad.py",
}
#: Exact gate tally pinned by the slice check binary.
GATE_TALLY = (
    "Pass: mb-wasmgc-tier9-b3 -- regressions=9 positives=11 negatives=6"
)
#: Floor for the writer gate assertion budget (measured 1179 without
#: validators provisioned: 24 validate + 20 compile legs skip; the
#: exact 1223 budget is pinned by test_writer_full_budget_exact when
#: WASM_TOOLS/WASMTIME resolve).
WRITER_ASSERTION_FLOOR = 1179
#: Pinned canonical linked-length golden (numeric sections plus
#: @name@, @linking@, @reloc.CODE@, and @reloc.DATA@ customs).
LINKED_LEN_GOLDEN = "linkedLen=223 goldenLen=223"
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
            prefix="mb-wasmgc-tier9-b3-")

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


class RegressionTier9B3Tests(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present,
    and absent pre-slice."""

    def test_b9_markers_present(self) -> None:
        """Each owned module defines its B9 helpers with exact names."""
        for rel, markers in MARKERS.items():
            text = Path(rel).read_text(encoding="utf-8")
            for marker in markers:
                with self.subTest(path=Path(rel).name, marker=marker):
                    self.assertIn(marker, text)

    def test_b9_notes_present(self) -> None:
        """Each new B9 Note block exists exactly once."""
        for note in NEW_NOTES:
            hits = [p for p in EDITED
                    if f"-- Note [{note}]" in p.read_text(encoding="utf-8")]
            with self.subTest(note=note):
                self.assertEqual(len(hits), 1,
                                 msg=f"Note [{note}] defined in {hits}")

    def test_simoracle_identity_conversion_gone(self) -> None:
        """The SimOracle build-wiring repair holds: the redundant
        identity ``fromIntegral`` on the ``IntMap.Key`` list is gone
        and the direct list remains."""
        text = SIM_SRC.read_text(encoding="utf-8")
        self.assertIn("zip [length (wmImports m) ..]", text)
        self.assertNotIn("zip [fromIntegral (length (wmImports m)) ..]",
                         text)

    def test_b9_markers_absent_pre_change(self) -> None:
        """The pre-slice tree has none of the B9 markers (the fix commit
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
    """positive (+) leg, unconditional: B9 shapes hold in source."""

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
        pre-existing registry drift (the identical Tier-8 leg fails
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
    """Scope: the ``mb-wasmgc-tier9-b3-check`` binary, strict warning
    flags build, ``+RTS -M512m -RTS``."""

    SLICE_INC = ["-inative-hs/wasmgc", "-inative-hs/mstg",
                 "-inative-hs/jstg"]
    SLICE_PKGS = ["containers", "directory", "filepath", "process"]
    PROBES = ("fib20-b9", "tailsum100000-b9", "mutualEvenOdd-b9",
              "adtTreeSum-b9", "listMapFold-b9")

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._tmp.name, "slice-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(
            CHECK, cls.work, "t9b3", extra_flags=STRICT_FLAGS,
            extra_pkgs=cls.SLICE_PKGS, extra_inc=cls.SLICE_INC)
        cls.gate_out = run_gate(cls.exe, cls.work, "t9b3-check.out")
        cls.wasmtime = find_validator("wasmtime")
        cls.wasm_tools = find_validator("wasm-tools")

    def test_build_is_warning_clean(self) -> None:
        """The slice gate source builds clean under the strict set."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_tier9_b3_leg_passes(self) -> None:
        """The slice leg passes with the exact triad counts."""
        self.assertIn(GATE_TALLY, self.gate_out)

    def test_no_fail_lines(self) -> None:
        """Zero ``FAIL`` lines anywhere in the gate output."""
        fails = [ln for ln in self.gate_out.splitlines()
                 if ln.startswith("FAIL")]
        self.assertEqual(fails, [],
                         msg=f"gate failures: {fails[:10]}")

    def test_independent_validation(self) -> None:
        """INV-QUAL-002: ``wasm-tools validate`` passes over all five
        canonical B9 end-to-end binaries when the validator resolves,
        honest ``SKIP`` otherwise."""
        if self.wasm_tools is None:
            self.assertIn("INFO external/wasm-tools: SKIP", self.gate_out)
        else:
            for probe in self.PROBES:
                with self.subTest(probe=probe):
                    self.assertIn(
                        f"INFO external/wasm-tools-validate/{probe}: PASS",
                        self.gate_out)

    def test_independent_compilation(self) -> None:
        """INV-QUAL-002: ``wasmtime compile`` passes over all five
        canonical B9 end-to-end binaries when the validator resolves,
        honest ``SKIP`` otherwise."""
        if self.wasmtime is None:
            self.assertIn("INFO external/wasmtime: SKIP", self.gate_out)
        else:
            for probe in self.PROBES:
                with self.subTest(probe=probe):
                    self.assertIn(
                        f"INFO external/wasmtime-compile/{probe}: PASS",
                        self.gate_out)


class LiveFullGateNoRegressionTests(SharedWorkdir, unittest.TestCase):
    """Scope: the three pre-existing checks covering the touched
    slices plus the Tier-6, Tier-7, and Tier-8 B3 checks, strict
    ``-Wall -Werror`` builds, ``+RTS -M512m -RTS``."""

    FULL_CHECKS = {
        "writer": "WasmGcWriterCheck.hs",
        "heap": "WasmGcHeapCheck.hs",
        "canonical": "WasmGcCanonicalE2eCheck.hs",
        "tier6b3": "MbWasmgcTier6B3Check.hs",
        "tier7b3": "MbWasmgcTier7B3Check.hs",
        "tier8b3": "MbWasmgcTier8B3Check.hs",
    }
    FULL_PKGS = ["containers", "directory", "filepath", "process"]
    MSTG_INC = ["-inative-hs/wasmgc", "-inative-hs/mstg",
                "-inative-hs/jstg"]
    SLICE_INC = ["-inative-hs/wasmgc"]
    CHECK_INC = {
        "writer": MSTG_INC,
        "heap": MSTG_INC,
        "canonical": MSTG_INC,
        "tier6b3": MSTG_INC,
        "tier7b3": SLICE_INC,
        "tier8b3": MSTG_INC,
    }
    # Expected pass line per retained gate (the Tier-6/7/8 B3 gates
    # print their triad tallies instead of a "<n>/<m> passed" line;
    # the writer gate prints an assertion budget instead).
    PASS_LINES = {
        "tier6b3": ("Pass: mb-wasmgc-tier6-b3 -- regressions=10 "
                    "positives=12 negatives=28"),
        "tier7b3": ("Pass: mb-wasmgc-tier7-b3 -- regressions=11 "
                    "positives=12 negatives=6"),
        "tier8b3": ("Pass: mb-wasmgc-tier8-b3 -- regressions=12 "
                    "positives=12 negatives=6"),
        "writer": "0 failures",
    }

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        # Provision the external validators for the writer full gate:
        # it resolves them via WASM_TOOLS/WASMTIME or PATH only, and
        # on Nix machines they live outside PATH, which would skip
        # 24 validate + 20 compile legs. Honest None when
        # unresolvable (the budget tests skip to the floor then).
        cls.writer_env: dict[str, str] | None = None
        wasm_tools = find_validator("wasm-tools")
        wasmtime = find_validator("wasmtime")
        if wasm_tools is not None and wasmtime is not None:
            cls.writer_env = {"WASM_TOOLS": wasm_tools,
                              "WASMTIME": wasmtime}
        cls.outs: dict[str, str] = {}
        for tag, name in cls.FULL_CHECKS.items():
            work = Path(cls._tmp.name, f"full-{tag}")
            work.mkdir(parents=True, exist_ok=True)
            _log, exe = compile_check(
                WASMGHC / name, work, f"full-{tag}",
                extra_flags=["-Wall", "-Werror"],
                extra_pkgs=cls.FULL_PKGS,
                extra_inc=cls.CHECK_INC[tag])
            gate_env = cls.writer_env if tag == "writer" else None
            cls.outs[tag] = run_gate(exe, work, f"full-{tag}.out",
                                     env=gate_env)

    def test_full_gates_still_pass(self) -> None:
        """No new failures in any pre-existing leg (the slice is
        additive: identical emission, subset-only folding)."""
        for tag in self.FULL_CHECKS:
            with self.subTest(check=tag):
                out = self.outs[tag]
                fails = [ln for ln in out.splitlines()
                         if ln.startswith("FAIL")]
                self.assertEqual(fails, [],
                                 msg=f"new failures in {tag}: {fails[:10]}")
                self.assertIn(self.PASS_LINES.get(tag, "passed"), out)

    def test_writer_assertion_budget_floor(self) -> None:
        """The writer gate keeps at least its validator-less assertion
        budget with zero failures (the fused driver changes no stock
        byte). This leg runs in every environment, provisioned or
        not."""
        out = self.outs["writer"]
        match = re.search(
            r"WasmGcWriterCheck: (\d+) assertions, (\d+) failures", out)
        self.assertIsNotNone(match, msg="writer tally line missing")
        assert match is not None
        total, failures = int(match.group(1)), int(match.group(2))
        self.assertEqual(failures, 0)
        self.assertGreaterEqual(total, WRITER_ASSERTION_FLOOR,
                                msg=f"writer budget shrank: {total}")

    def test_writer_full_budget_exact(self) -> None:
        """The writer gate runs its FULL budget -- exactly ``1223``
        assertions at ``0`` failures -- with the validators
        provisioned (24 ``wasm-tools validate`` + 20
        ``wasmtime compile`` legs that otherwise skip). Honest skip
        when the validators do not resolve on this machine."""
        if self.writer_env is None:
            self.skipTest("wasm-tools/wasmtime unresolvable "
                          "(reduced budget)")
        self.assertIn(
            "WasmGcWriterCheck: 1223 assertions, 0 failures",
            self.outs["writer"])

    def test_canonical_linked_length_pinned(self) -> None:
        """The canonical gate keeps the ``223`` linked-length golden
        (the B9 folds never touch the stock link path)."""
        out = self.outs["canonical"]
        self.assertIn(LINKED_LEN_GOLDEN, out)


class NegativeFailClosedTests(unittest.TestCase):
    """negative (-) leg: refusal taxonomy pinned in source."""

    def test_fail_closed_prefixes_stable(self) -> None:
        """Each owned slice keeps refusing with its own prefix
        (``WasmGcSimOracle`` is total by design: decoding never
        refuses with a slice prefix)."""
        cases = [
            (PIPELINE_SRC, "e2e-pipeline:"),
            (WRITER_SRC, "b3-writer:"),
            (HEAP_SRC, "heap-lowering:"),
        ]
        for path, prefix in cases:
            with self.subTest(path=path.name):
                text = path.read_text(encoding="utf-8")
                self.assertIn(f'"{prefix}', text)

    def test_negative_canaries_present(self) -> None:
        """The new fail-closed shapes exist in the slice leg."""
        text = CHECK.read_text(encoding="utf-8")
        for name in ("writer-oob", "b9-preserves-refusal",
                     "remap-oob", "b9-entry-unknown",
                     "leb-truncated", "leb-u32-overflow"):
            with self.subTest(neg=name):
                self.assertIn(f'"{name}"', text)


if __name__ == "__main__":
    unittest.main()
