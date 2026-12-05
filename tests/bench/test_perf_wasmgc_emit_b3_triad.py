from __future__ import annotations

"""INV-QUAL-007 triad for Batch 128 perf slice (perf/wasmgc-emit-b3).

WasmGC binary writer / LEB128 / heap & closure lowering O(N log N)
single-pass optimization under ``native-hs/wasmgc/``: strict
``Data.ByteString.Builder`` emission plus ``Map``/``Set`` single-pass
traversals replace quadratic ``(++)``/``nub``/``elem`` scans and
repeated linear table walks, with deterministic Wasm bytes and
fail-closed refusal behavior preserved.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/wasmgc/PerfWasmgcEmitB3Check.hs``):

* regression: every B3 shape this slice adds is pinned present in
  source and absent at ``HEAD`` (``Note [B3 WasmGC Emit Perf]`` plus
  its Builder/set-fused helpers in all twelve owned modules, the
  agreement/scaling/refusal legs, and the slice commit scope); the
  live gate legs fail on the pre-fix tree (new helpers missing) and
  pass here.
* positive (+): the check binary builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all asserts pass -- B3/legacy
  agreement, exact linear scaling pins, and corpus-scale
  single-pass behavior; every ``See Note`` reference resolves; no
  benchmark-name special-casing and no new toggle mechanisms.
* negative (-): corrupt/out-of-contract inputs still fail closed --
  out-of-range const literals, truncated/overlong LEB128, bad
  splice magic, duplicate arity tags and export symbols, unknown
  tail-callee/type indices, out-of-range lookups, and empty probe
  emission; the owned sources carry zero benchmark literals and
  gain no toggle mechanisms relative to ``HEAD``.

Run::

    python3 -m unittest tests.bench.test_perf_wasmgc_emit_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``perf-wasmgc-emit-b3-check`` binary with ``-Wall -Werror
-Wincomplete-patterns -O0`` and runs it, asserting the exact triad
tally. A retained leg rebuilds the sibling
``wasmgc-linksection-check`` binary (wasmgc-local only, so it builds
inside sparse worktrees that omit ``native-hs/mstg``) and asserts it
still exits 0 -- the FULL writer/closure/rep-norm checks need
``Mstg.Ast`` and cannot build in such a sparse worktree either way,
so the LinkSection gate is the in-tree byte-identity witness here
(the coordinator re-runs the FULL checks on full ``master`` at
harvest).
"""

import re
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
WASMGCDIR = REPO / "native-hs" / "wasmgc"

LEB128 = WASMGCDIR / "WasmGcLeb128.hs"
AST = WASMGCDIR / "WasmGcAst.hs"
WRITER = WASMGCDIR / "WasmGcBinaryWriter.hs"
CLOSURE = WASMGCDIR / "WasmGcClosureLayout.hs"
DRIVER = WASMGCDIR / "WasmGcDriverMain.hs"
E2E = WASMGCDIR / "WasmGcE2eBridge.hs"
EXNTABLE = WASMGCDIR / "WasmGcExnTable.hs"
HEAP = WASMGCDIR / "WasmGcHeapLowering.hs"
LINK = WASMGCDIR / "WasmGcLinkSection.hs"
REPNORM = WASMGCDIR / "WasmGcRepNorm.hs"
TAILWASI = WASMGCDIR / "WasmGcTailAndWasiAst.hs"
MSTGTO = WASMGCDIR / "MstgToWasmGc.hs"
CHECK = WASMGCDIR / "PerfWasmgcEmitB3Check.hs"
RETAINED_CHECK = WASMGCDIR / "WasmGcLinkSectionCheck.hs"
TRIAD = Path(__file__)

#: Slice sources scanned by the shape legs (twelve implementation files
#: plus the new check binary).
EDITED = [
    LEB128, AST, WRITER, CLOSURE, DRIVER, E2E, EXNTABLE, HEAP, LINK,
    REPNORM, TAILWASI, MSTGTO, CHECK,
]

#: The single new Note this slice defines.
NEW_NOTES = ["B3 WasmGC Emit Perf"]

#: Files this slice may touch (twelve implementation files plus the new
#: check and this triad test).
OWNED = {
    "native-hs/wasmgc/MstgToWasmGc.hs",
    "native-hs/wasmgc/WasmGcAst.hs",
    "native-hs/wasmgc/WasmGcBinaryWriter.hs",
    "native-hs/wasmgc/WasmGcClosureLayout.hs",
    "native-hs/wasmgc/WasmGcDriverMain.hs",
    "native-hs/wasmgc/WasmGcE2eBridge.hs",
    "native-hs/wasmgc/WasmGcExnTable.hs",
    "native-hs/wasmgc/WasmGcHeapLowering.hs",
    "native-hs/wasmgc/WasmGcLeb128.hs",
    "native-hs/wasmgc/WasmGcLinkSection.hs",
    "native-hs/wasmgc/WasmGcRepNorm.hs",
    "native-hs/wasmgc/WasmGcTailAndWasiAst.hs",
    "native-hs/wasmgc/PerfWasmgcEmitB3Check.hs",
    "tests/bench/test_perf_wasmgc_emit_b3_triad.py",
}

#: New B3 identifiers this slice must define, per owning file.
B3_HELPERS = {
    "native-hs/wasmgc/WasmGcLeb128.hs": [
        "putU32B3", "putU64B3", "putS32B3", "putS64B3", "putS33B3",
        "putVecB3", "putNameB3",
    ],
    "native-hs/wasmgc/WasmGcBinaryWriter.hs": [
        "putVecOfB3", "putInstrB3", "putBodyB3", "putCodeB3",
        "writeWasmBuilderB3",
    ],
    "native-hs/wasmgc/WasmGcHeapLowering.hs": [
        "optWasmBodyB3Fused", "censusBodyB3", "sigTableB3",
        "checkReturnCallTypesB3",
    ],
    "native-hs/wasmgc/WasmGcAst.hs": [
        "flattenTypesB3", "indexSubTypesB3", "lookupSubTypeB3",
    ],
    "native-hs/wasmgc/WasmGcExnTable.hs": [
        "checkDistinctB3", "coalesceExnFramesB3", "canonExnTableB3",
    ],
    "native-hs/wasmgc/WasmGcLinkSection.hs": [
        "checkExportDupesB3", "internAllB3", "staticLinkUnitsB3",
    ],
    "native-hs/wasmgc/WasmGcRepNorm.hs": ["heapRepSetB3", "isHeapRepB3"],
    "native-hs/wasmgc/WasmGcTailAndWasiAst.hs": [
        "countInstrsB3", "putMemorySectionB3",
    ],
    "native-hs/wasmgc/WasmGcClosureLayout.hs": ["layoutCensusB3"],
    "native-hs/wasmgc/MstgToWasmGc.hs": ["dedupElemB3", "exportNamesUniqueB3"],
    "native-hs/wasmgc/WasmGcE2eBridge.hs": ["checkE2eHeapProbeB3"],
    "native-hs/wasmgc/WasmGcDriverMain.hs": ["isFlag"],
}

#: Benchmark/workload literals that must never appear in the slice
#: sources (INV-QUAL-006: zero benchmark-name special-casing).
BANNED_TOKENS = (
    '"nqueens"',
    '"tail-sum"',
    '"primes"',
    '"fib"',
    '"tak"',
    '"collatz"',
    '"nofib"',
    '"binary-trees"',
    '"spectral-norm"',
    '"mandelbrot"',
)

GHC_FLAGS = [
    "--make", "-O0", "-Wall", "-Werror", "-Wincomplete-patterns",
    "-threaded", "-rtsopts",
    "-hide-all-packages", "-package", "base", "-package", "bytestring",
    "-package", "containers",
    "-inative-hs/wasmgc", "-main-is", "Main",
]


def run(cmd: list[str], **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, capture_output=True, text=True, cwd=REPO, **kwargs)


def git_diff_names() -> list[str]:
    proc = run(["git", "diff", "HEAD", "--name-only"])
    assert proc.returncode == 0, proc.stderr
    return [line.strip() for line in proc.stdout.splitlines() if line.strip()]


def git_added_lines(paths: list[str]) -> list[str]:
    proc = run(["git", "diff", "HEAD", "--", *paths])
    assert proc.returncode == 0, proc.stderr
    out = []
    for line in proc.stdout.splitlines():
        if line.startswith("+") and not line.startswith("+++"):
            out.append(line[1:])
    return out


class SliceScopeTest(unittest.TestCase):
    def test_owned_scope_only(self) -> None:
        names = git_diff_names()
        owned_hits = [n for n in names if n in OWNED]
        self.assertTrue(owned_hits, "slice touches no owned file")
        for name in names:
            self.assertIn(name, OWNED, f"out-of-scope change: {name}")

    def test_new_helpers_absent_at_head(self) -> None:
        proc = run(["git", "show", f"HEAD:{WRITER.relative_to(REPO).as_posix()}"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for token in ("putInstrB3", "writeWasmBuilderB3", "Note [B3 WasmGC Emit Perf]"):
            self.assertNotIn(token, proc.stdout)
        proc = run(["git", "show", f"HEAD:{HEAP.relative_to(REPO).as_posix()}"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for token in ("optWasmBodyB3Fused", "censusBodyB3", "sigTableB3"):
            self.assertNotIn(token, proc.stdout)

    def test_new_check_absent_at_head(self) -> None:
        proc = run(["git", "cat-file", "-e", "HEAD:native-hs/wasmgc/PerfWasmgcEmitB3Check.hs"])
        self.assertNotEqual(proc.returncode, 0)


class NoteShapeTest(unittest.TestCase):
    def test_note_present_in_all_owned_sources(self) -> None:
        for path in EDITED:
            if path == CHECK:
                continue
            text = path.read_text()
            for note in NEW_NOTES:
                self.assertIn(f"Note [{note}]", text, f"{path.name} lacks Note [{note}]")

    def test_see_note_refs_resolve(self) -> None:
        notes = set()
        for path in EDITED:
            notes.update(re.findall(r"Note \[([^\]]+)\]", path.read_text()))
        for path in EDITED:
            for ref in re.findall(r"See Note \[([^\]]+)\]", path.read_text()):
                if ref in NEW_NOTES:
                    self.assertIn(ref, notes, f"{path.name}: dangling See Note [{ref}]")

    def test_b3_helpers_present_per_file(self) -> None:
        for rel, idents in B3_HELPERS.items():
            text = (REPO / rel).read_text()
            for ident in idents:
                self.assertIn(ident, text, f"{rel} lacks B3 helper {ident}")

    def test_no_benchmark_literals(self) -> None:
        for path in EDITED:
            text = path.read_text()
            for token in BANNED_TOKENS:
                self.assertNotIn(token, text, f"{path.name} carries benchmark literal {token}")

    def test_no_new_flags_or_toggles(self) -> None:
        added = git_added_lines([p.relative_to(REPO).as_posix() for p in EDITED if p != TRIAD])
        flag_like = re.compile(r'"--[a-z][a-z0-9-]*(=.+)?"')
        for line in added:
            stripped = line.strip()
            if stripped.startswith("--"):
                continue
            self.assertIsNone(
                flag_like.search(line),
                f"new CLI-flag-looking literal added: {line.strip()}",
            )
            self.assertNotIn("lookupEnv", line)
            self.assertNotIn("getEnv ", line)


class SliceGateTest(unittest.TestCase):
    def test_check_builds_and_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = str(Path(tmp) / "obj")
            exe = str(Path(tmp) / "perf-wasmgc-emit-b3-check")
            build = run(
                ["ghc", *GHC_FLAGS,
                 "native-hs/wasmgc/PerfWasmgcEmitB3Check.hs",
                 "-outputdir", obj, "-o", exe],
                timeout=600,
            )
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            proc = run([exe], timeout=600)
            self.assertEqual(proc.returncode, 0, proc.stdout[-4000:] + proc.stderr[-2000:])
            match = re.search(r"done: (\d+) passed, (\d+) failed", proc.stdout)
            self.assertIsNotNone(match, proc.stdout[-2000:])
            assert match is not None
            passed, failed = int(match.group(1)), int(match.group(2))
            self.assertEqual(failed, 0)
            self.assertEqual(passed, 63)

    def test_retained_linksection_gate(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = str(Path(tmp) / "obj")
            exe = str(Path(tmp) / "wasmgc-linksection-check")
            build = run(
                ["ghc", *GHC_FLAGS,
                 "native-hs/wasmgc/WasmGcLinkSectionCheck.hs",
                 "-outputdir", obj, "-o", exe],
                timeout=600,
            )
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            proc = run([exe], timeout=600)
            self.assertEqual(proc.returncode, 0, proc.stdout[-4000:] + proc.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
