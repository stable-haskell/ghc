from __future__ import annotations

"""INV-QUAL-007 triad for Batch 131 perf slice (perf/wasmgc-host-ffi-b3).

WasmGC JS-FFI, WASI host bridge, multi-linker, phase-2
emitter/verifier and WIT component O(N log N) optimization under
``native-hs/wasmgc/``: strict ``Data.Map``/``Data.Set`` single-pass
traversals, difference-list accumulators and ``Builder`` framing
replace quadratic ``(++)``/``nub``/``elem`` scans and repeated
linear table walks, with deterministic Wasm/MJS/WIT output and
fail-closed refusal behavior preserved.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/wasmgc/PerfWasmgcHostFfiB3Check.hs``):

* regression: every B3 shape this slice adds is pinned present in
  source and absent at ``HEAD`` (``Note [B3 WasmGC Host FFI Perf]``
  plus its Map/Set/Builder helpers in all eighteen owned modules,
  the agreement legs, and the slice commit scope); the live gate
  legs fail on the pre-fix tree (new helpers missing) and pass
  here.
* positive (+): the check binary builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all asserts pass --
  B3/legacy agreement, scaled single-pass pins; every ``See
  Note`` reference resolves; no benchmark-name special-casing
  and no new toggle mechanisms.
* negative (-): corrupt/out-of-contract inputs still fail closed --
  out-of-range placeholders, unknown builtins/signatures, duplicate
  exports, unknown handle releases, cyclic graphs, truncated
  sections; the owned sources carry zero benchmark literals and
  gain no toggle mechanisms relative to ``HEAD``.

Run::

    python3 -m unittest tests.bench.test_perf_wasmgc_host_ffi_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg
rebuilds the ``perf-wasmgc-host-ffi-b3-check`` binary (wasmgc-local
only: it exercises only modules whose transitive imports are
present in a sparse worktree, so it builds without ``Mstg``) and
runs it, asserting the exact triad tally.
"""

import re
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
WASMGCDIR = REPO / "native-hs" / "wasmgc"

MSTG_SITES = WASMGCDIR / "MstgJsFfiSites.hs"
CALLBACK = WASMGCDIR / "WasmGcCallbackTable.hs"
EXN = WASMGCDIR / "WasmGcExnDispatch.hs"
AST = WASMGCDIR / "WasmGcJsFfiAst.hs"
LOWER = WASMGCDIR / "WasmGcJsFfiLower.hs"
BUILTINS = WASMGCDIR / "WasmGcJsStringBuiltins.hs"
MJS = WASMGCDIR / "WasmGcMjsEmitter.hs"
MSTG_FFI = WASMGCDIR / "WasmGcMstgJsFfi.hs"
LINKER = WASMGCDIR / "WasmGcMultiLinker.hs"
EMITTER = WASMGCDIR / "WasmGcPhase2Emitter.hs"
VERIFIER2 = WASMGCDIR / "WasmGcPhase2Verifier.hs"
PIPELINE = WASMGCDIR / "WasmGcPipeline.hs"
SAFEPOINT = WASMGCDIR / "WasmGcRtsSafepoint.hs"
SIMD = WASMGCDIR / "WasmGcSimdTables.hs"
VERIFIER = WASMGCDIR / "WasmGcVerifier.hs"
DRIVER = WASMGCDIR / "WasmGcWasiDriver.hs"
BRIDGE = WASMGCDIR / "WasmGcWasiHostBridge.hs"
WIT = WASMGCDIR / "WasmGcWitComponent.hs"
CHECK = WASMGCDIR / "PerfWasmgcHostFfiB3Check.hs"
TRIAD = Path(__file__)

#: Slice sources scanned by the shape legs (eighteen implementation
#: files plus the new check binary).
EDITED = [
    MSTG_SITES, CALLBACK, EXN, AST, LOWER, BUILTINS, MJS, MSTG_FFI,
    LINKER, EMITTER, VERIFIER2, PIPELINE, SAFEPOINT, SIMD, VERIFIER,
    DRIVER, BRIDGE, WIT, CHECK,
]

#: The single new Note this slice defines.
NEW_NOTES = ["B3 WasmGC Host FFI Perf"]

#: Files this slice may touch (eighteen implementation files plus the
#: new check and this triad test).
OWNED = {
    "native-hs/wasmgc/MstgJsFfiSites.hs",
    "native-hs/wasmgc/WasmGcCallbackTable.hs",
    "native-hs/wasmgc/WasmGcExnDispatch.hs",
    "native-hs/wasmgc/WasmGcJsFfiAst.hs",
    "native-hs/wasmgc/WasmGcJsFfiLower.hs",
    "native-hs/wasmgc/WasmGcJsStringBuiltins.hs",
    "native-hs/wasmgc/WasmGcMjsEmitter.hs",
    "native-hs/wasmgc/WasmGcMstgJsFfi.hs",
    "native-hs/wasmgc/WasmGcMultiLinker.hs",
    "native-hs/wasmgc/WasmGcPhase2Emitter.hs",
    "native-hs/wasmgc/WasmGcPhase2Verifier.hs",
    "native-hs/wasmgc/WasmGcPipeline.hs",
    "native-hs/wasmgc/WasmGcRtsSafepoint.hs",
    "native-hs/wasmgc/WasmGcSimdTables.hs",
    "native-hs/wasmgc/WasmGcVerifier.hs",
    "native-hs/wasmgc/WasmGcWasiDriver.hs",
    "native-hs/wasmgc/WasmGcWasiHostBridge.hs",
    "native-hs/wasmgc/WasmGcWitComponent.hs",
    "native-hs/wasmgc/PerfWasmgcHostFfiB3Check.hs",
    "tests/bench/test_perf_wasmgc_host_ffi_b3_triad.py",
}

#: New B3 identifiers this slice must define, per owning file.
B3_HELPERS = {
    "native-hs/wasmgc/MstgJsFfiSites.hs": [
        "planJsImportsB3", "lookupSiteIndexB3",
    ],
    "native-hs/wasmgc/WasmGcCallbackTable.hs": [
        "canonSigsB3", "sigIndexOfB3",
    ],
    "native-hs/wasmgc/WasmGcExnDispatch.hs": [
        "coalesceCatchesB3", "canonCastArmsB3", "canonTryTableB3",
    ],
    "native-hs/wasmgc/WasmGcJsFfiAst.hs": [
        "sortedPlaceholdersB3", "validateSnippetB3",
    ],
    "native-hs/wasmgc/WasmGcJsFfiLower.hs": [
        "internSigsB3", "checkDupesB3", "collectRefFuncsB3",
        "tlSigIdxOfB3",
    ],
    "native-hs/wasmgc/WasmGcJsStringBuiltins.hs": [
        "jsStringImportsB3", "lookupBuiltinB3",
    ],
    "native-hs/wasmgc/WasmGcMjsEmitter.hs": [
        "modNamesB3", "modGroupsB3", "renderSnippetFnB3", "emitMjsB3",
    ],
    "native-hs/wasmgc/WasmGcMstgJsFfi.hs": [
        "mstgImportDeclsB3", "lowerMstgJsFfiB3",
    ],
    "native-hs/wasmgc/WasmGcMultiLinker.hs": [
        "mergeMstgModulesB3", "linkReachableB3",
    ],
    "native-hs/wasmgc/WasmGcPhase2Emitter.hs": [
        "phase2MemoryB3", "compilePhase2B3",
    ],
    "native-hs/wasmgc/WasmGcPhase2Verifier.hs": [
        "countTailCallsB3", "verifyPhase2BytesB3",
    ],
    "native-hs/wasmgc/WasmGcPipeline.hs": [
        "selectE2eProgramsB3", "censusTailCallsB3",
    ],
    "native-hs/wasmgc/WasmGcRtsSafepoint.hs": [
        "groupEdgesB3", "checkFinalizerGraphB3", "canonSafepointTableB3",
    ],
    "native-hs/wasmgc/WasmGcSimdTables.hs": [
        "vecEntries", "vecEntriesB3", "encodeElemSectionB3",
    ],
    "native-hs/wasmgc/WasmGcVerifier.hs": [
        "declaredSupersB3", "importTypeIdxsB3", "checkExportDupesB3",
    ],
    "native-hs/wasmgc/WasmGcWasiDriver.hs": [
        "orderedNubB3", "addSigsB3",
    ],
    "native-hs/wasmgc/WasmGcWasiHostBridge.hs": [
        "liveMapB3", "lookupLiveB3", "dropResourceB3", "checkNoLeakB3",
    ],
    "native-hs/wasmgc/WasmGcWitComponent.hs": [
        "checkInstanceGraphB3", "toImportsB3", "toExportsB3",
    ],
    "native-hs/wasmgc/PerfWasmgcHostFfiB3Check.hs": [
        "agreementPlaceholders", "agreementBuiltins", "agreementLower",
        "agreementCallback", "agreementExn", "agreementSafepoint",
        "agreementSimd", "agreementVerifier", "agreementBridge",
        "agreementWit", "agreementPhase2", "positiveScaled",
        "negativeRefusals",
    ],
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

#: Toggle-mechanism markers that must not be added by this slice
#: (INV-QUAL-006: zero new flags).
BANNED_TOGGLES = (
    "getEnv",
    "lookupEnv",
    "getArgs",
    "getOpt",
    "System.Environment",
    "System.Console.GetOpt",
)


def run(cmd: list[str], **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, capture_output=True, text=True, **kwargs)


def git_head_text(rel: str) -> str | None:
    proc = run(["git", "show", f"HEAD:{rel}"], cwd=str(REPO))
    if proc.returncode != 0:
        return None
    return proc.stdout


def worktree_status_paths() -> set[str]:
    proc = run(["git", "status", "--porcelain"], cwd=str(REPO))
    assert proc.returncode == 0, proc.stderr
    paths: set[str] = set()
    for line in proc.stdout.splitlines():
        line = line.rstrip()
        if not line:
            continue
        # Porcelain v1: XY <path>[ -> <orig>]; renames quote both.
        rest = line[3:]
        if " -> " in rest:
            rest = rest.split(" -> ", 1)[1]
        rest = rest.strip().strip('"')
        paths.add(rest)
    return paths


class RegressionTest(unittest.TestCase):
    """The B3 shapes exist now and did not exist at HEAD."""

    def test_note_present_in_all_owned_sources(self) -> None:
        for path in EDITED:
            with self.subTest(path=path.name):
                text = path.read_text()
                for note in NEW_NOTES:
                    self.assertIn(f"Note [{note}]", text)

    def test_helpers_present_in_owned_sources(self) -> None:
        for rel, helpers in B3_HELPERS.items():
            if rel == "tests/bench/test_perf_wasmgc_host_ffi_b3_triad.py":
                continue
            with self.subTest(path=rel):
                text = (REPO / rel).read_text()
                for helper in helpers:
                    self.assertIn(helper, text)

    def test_helpers_absent_at_head(self) -> None:
        for rel, helpers in B3_HELPERS.items():
            if rel.endswith("PerfWasmgcHostFfiB3Check.hs"):
                with self.subTest(path=rel):
                    self.assertIsNone(git_head_text(rel))
                continue
            with self.subTest(path=rel):
                old = git_head_text(rel)
                self.assertIsNotNone(old, f"{rel} is not tracked at HEAD")
                assert old is not None
                for helper in helpers:
                    # ``vecEntries`` predates the slice as an internal
                    # helper; the slice only promotes it to an export.
                    if helper == "vecEntries":
                        continue
                    self.assertNotIn(helper, old)

    def test_commit_scope_is_owned_only(self) -> None:
        touched = worktree_status_paths()
        # This triad and the slice sources are the only allowed paths.
        self.assertTrue(touched, "expected slice changes in the worktree")
        for path in touched:
            with self.subTest(path=path):
                self.assertIn(path, OWNED)


class PositiveTest(unittest.TestCase):
    """The check binary builds warning-clean and every leg passes."""

    def test_see_note_references_resolve(self) -> None:
        for path in EDITED:
            with self.subTest(path=path.name):
                text = path.read_text()
                notes = set(re.findall(r"Note \[([^\]]+)\]", text))
                sees = set(re.findall(r"See Note \[([^\]]+)\]", text))
                for ref in sees:
                    self.assertIn(ref, notes)

    def test_no_benchmark_literals_in_slice_sources(self) -> None:
        for path in EDITED:
            with self.subTest(path=path.name):
                text = path.read_text()
                for token in BANNED_TOKENS:
                    self.assertNotIn(token, text)

    def test_no_new_toggle_mechanisms(self) -> None:
        proc = run(["git", "diff", "--", *sorted(OWNED)], cwd=str(REPO))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        added = "\n".join(
            line[1:]
            for line in proc.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++")
        )
        for toggle in BANNED_TOGGLES:
            with self.subTest(toggle=toggle):
                self.assertNotIn(toggle, added)

    def test_check_binary_builds_and_passes(self) -> None:
        import os

        ghc = os.environ.get(
            "PINNED_GHC",
            "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
            "ghc-jvm-native-oracle-9.14/bin/ghc",
        )
        with tempfile.TemporaryDirectory() as tmp:
            objdir = str(Path(tmp) / "obj")
            outbin = str(Path(tmp) / "perf-wasmgc-host-ffi-b3-check")
            build = run(
                [
                    ghc, "--make", "-O0", "-Wall", "-Werror",
                    "-Wincomplete-patterns", "-threaded", "-rtsopts",
                    "-hide-all-packages", "-package", "base",
                    "-package", "bytestring", "-package", "containers",
                    "-inative-hs/wasmgc", "-main-is", "Main",
                    "native-hs/wasmgc/PerfWasmgcHostFfiB3Check.hs",
                    "-outputdir", objdir, "-o", outbin,
                ],
                cwd=str(REPO),
            )
            self.assertEqual(build.returncode, 0, build.stderr)
            gate = run(
                [outbin, "+RTS", "-N2", "-M1024m", "-RTS"], cwd=str(REPO)
            )
            self.assertEqual(gate.returncode, 0, gate.stdout + gate.stderr)
            match = re.search(r"DONE (\d+) (\d+)", gate.stdout)
            self.assertIsNotNone(match, gate.stdout)
            assert match is not None
            self.assertGreater(int(match.group(1)), 0)
            self.assertEqual(int(match.group(2)), 0)


class NegativeTest(unittest.TestCase):
    """Refusals stay fail-closed; slice hygiene holds."""

    def test_refusal_legs_all_pass(self) -> None:
        import os

        ghc = os.environ.get(
            "PINNED_GHC",
            "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
            "ghc-jvm-native-oracle-9.14/bin/ghc",
        )
        with tempfile.TemporaryDirectory() as tmp:
            objdir = str(Path(tmp) / "obj")
            outbin = str(Path(tmp) / "perf-wasmgc-host-ffi-b3-check")
            build = run(
                [
                    ghc, "--make", "-O0", "-Wall", "-Werror",
                    "-Wincomplete-patterns", "-threaded", "-rtsopts",
                    "-hide-all-packages", "-package", "base",
                    "-package", "bytestring", "-package", "containers",
                    "-inative-hs/wasmgc", "-main-is", "Main",
                    "native-hs/wasmgc/PerfWasmgcHostFfiB3Check.hs",
                    "-outputdir", objdir, "-o", outbin,
                ],
                cwd=str(REPO),
            )
            self.assertEqual(build.returncode, 0, build.stderr)
            gate = run(
                [outbin, "+RTS", "-N2", "-M1024m", "-RTS"], cwd=str(REPO)
            )
            self.assertEqual(gate.returncode, 0, gate.stdout + gate.stderr)
            for leg in ("N1", "N2", "N3", "N4", "N5", "N6", "N7", "N8"):
                with self.subTest(leg=leg):
                    self.assertRegex(gate.stdout, rf"PASS {leg} ")

    def test_triad_hygiene(self) -> None:
        text = TRIAD.read_text()
        self.assertTrue(
            text.startswith("from __future__ import annotations"),
            "triad must start with the future import",
        )
        self.assertNotIn("git " + "stash", text)


if __name__ == "__main__":
    unittest.main()
