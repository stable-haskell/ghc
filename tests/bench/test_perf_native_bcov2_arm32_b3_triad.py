from __future__ import annotations

"""INV-QUAL-007 triad for Batch 137 perf slice (perf/native-bcov2-arm32-b3).

BcoV2 lowering (``MstgToBcoV2*.hs``, ``BcoV2Main.hs``, ``HostVmFfiMain.hs``)
and Arm32 direct/ELF/unwind/verifier modules
(``Arm32DirectCompilerMain.hs``, ``Arm32ElfSimRunner.hs``,
``Arm32SimOracle.hs``, ``Arm32UnwindTables.hs``, ``Elf32Verifier.hs``,
``MstgToArm32Atoms.hs``) O(N log N) optimization under
``native-hs/codegen/``: strict ``Data.Map``/``Data.IntMap``/``Data.Set``
single-pass traversals, difference-list accumulators and ``unfoldrN``
streaming replace quadratic ``(++)``/``nub``/``elem`` scans and repeated
linear table walks, with deterministic outputs and fail-closed refusal
behavior preserved.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/codegen/PerfNativeBcov2Arm32B3Check.hs``):

* regression: every B3 shape this slice adds is pinned present in
  source and absent at ``HEAD`` (``Note [B3 BcoV2 Arm32 Perf]``
  plus its Map/IntMap/Set helpers in all ten owned modules, the
  agreement legs, and the slice commit scope); the live gate legs
  fail on the pre-fix tree (new helpers missing) and pass here.
* positive (+): the check binary builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all asserts pass --
  B3/legacy agreement, scaled single-pass pins; every ``See
  Note`` reference resolves; no benchmark-name special-casing
  and no new toggle mechanisms in added lines.
* negative (-): corrupt/out-of-contract inputs still fail closed --
  empty tables, unsorted/duplicate/unencodable unwind rows, frame
  violations, truncated artifacts, bad magic, overrunning dynamic
  tables, out-of-range segments, unknown exports; the owned sources
  gain zero benchmark literals and zero toggle mechanisms relative
  to ``HEAD``.

Run::

    python3 -m pytest tests/bench/test_perf_native_bcov2_arm32_b3_triad.py -v

The source-shape legs need no toolchain. The slice gate leg
rebuilds the ``perf-native-bcov2-arm32-b3-check`` binary (codegen-local
only, no Mstg/GHC-API shims needed: every linked module resolves
inside ``native-hs/codegen/``) and runs it, asserting the exact
triad tally (DONE 0 fails).
"""

import re
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
CODEGENDIR = REPO / "native-hs" / "codegen"

MOVES = CODEGENDIR / "MstgToBcoV2Moves.hs"
MSTGTOBCOV2 = CODEGENDIR / "MstgToBcoV2.hs"
BCOV2MAIN = CODEGENDIR / "BcoV2Main.hs"
HOSTVMFFIMAIN = CODEGENDIR / "HostVmFfiMain.hs"
DIRECTMAIN = CODEGENDIR / "Arm32DirectCompilerMain.hs"
SIMRUNNER = CODEGENDIR / "Arm32ElfSimRunner.hs"
SIMORACLE = CODEGENDIR / "Arm32SimOracle.hs"
UNWIND = CODEGENDIR / "Arm32UnwindTables.hs"
ELF32 = CODEGENDIR / "Elf32Verifier.hs"
ATOMS = CODEGENDIR / "MstgToArm32Atoms.hs"
CHECK = CODEGENDIR / "PerfNativeBcov2Arm32B3Check.hs"
TRIAD = Path(__file__)

#: Slice sources scanned by the shape legs (ten implementation
#: files plus the new check binary).
EDITED = [
    MOVES, MSTGTOBCOV2, BCOV2MAIN, HOSTVMFFIMAIN, DIRECTMAIN,
    SIMRUNNER, SIMORACLE, UNWIND, ELF32, ATOMS, CHECK,
]

#: The single new Note this slice defines.
NEW_NOTES = ["B3 BcoV2 Arm32 Perf"]

#: Files this slice may touch (ten implementation files plus the
#: new check and this triad test).
OWNED = {
    "native-hs/codegen/MstgToBcoV2Moves.hs",
    "native-hs/codegen/MstgToBcoV2.hs",
    "native-hs/codegen/BcoV2Main.hs",
    "native-hs/codegen/HostVmFfiMain.hs",
    "native-hs/codegen/Arm32DirectCompilerMain.hs",
    "native-hs/codegen/Arm32ElfSimRunner.hs",
    "native-hs/codegen/Arm32SimOracle.hs",
    "native-hs/codegen/Arm32UnwindTables.hs",
    "native-hs/codegen/Elf32Verifier.hs",
    "native-hs/codegen/MstgToArm32Atoms.hs",
    "native-hs/codegen/PerfNativeBcov2Arm32B3Check.hs",
    "tests/bench/test_perf_native_bcov2_arm32_b3_triad.py",
}

#: New B3 identifiers this slice must define, per owning file.
B3_HELPERS = {
    "native-hs/codegen/MstgToBcoV2Moves.hs": [
        "resolveSlotMovesB3", "dedupB3", "tmpSlotB3", "popReadyB3",
        "extractCycleB3", "orderCycleB3", "emitCycleB3",
    ],
    "native-hs/codegen/MstgToBcoV2.hs": [
        "primArithOfB3", "primArithTableB3", "isMutRefPrimopB3",
        "MutTrieB3", "mutTrieB3", "mutExactSetB3", "trieMatchB3",
        "resolveBodiesB3", "dstSlotsForB3", "captureIdentsB3",
        "eraseTrModuleB3", "closeSeedB3",
    ],
    "native-hs/codegen/BcoV2Main.hs": [
        "missingModulesB3", "artifactCountsB3",
    ],
    "native-hs/codegen/HostVmFfiMain.hs": [
        "splitCommaB3", "jvmKernelTableB3", "parseKernelB3",
        "clrKernelTableB3", "parseClrKernelB3",
        "wasmKernelTableB3", "parseWasmKernelB3",
    ],
    "native-hs/codegen/Arm32DirectCompilerMain.hs": [
        "hasSuffixB3", "mergeModulesB3", "entryArityIndexB3",
        "entryArityB3",
    ],
    "native-hs/codegen/Arm32ElfSimRunner.hs": [
        "segIndexB3", "findSegB3", "parseDynB3", "bytesFromMemB3",
        "emptyChunksB3", "snocChunkB3", "concatChunksB3",
    ],
    "native-hs/codegen/Arm32SimOracle.hs": [
        "showHexWB3", "isVfpDataNiblB3", "isMiscNiblB3",
        "isMiscTB3", "isUbfxTB3", "isExtraLsNiblB3", "ldmAddrsB3",
    ],
    "native-hs/codegen/Arm32UnwindTables.hs": [
        "buildExidxSectionB3", "checkFrameShapeB3", "cfiForFrameB3",
    ],
    "native-hs/codegen/Elf32Verifier.hs": [
        "getCStringB3", "overlapsSortedB3", "checkRelocsB3",
        "checkInfoB3", "verifyElf32B3",
    ],
    "native-hs/codegen/MstgToArm32Atoms.hs": [
        "topIndexB3", "findTopB3", "findEntryB3",
        "patchTextGotDeltaB3",
    ],
    "native-hs/codegen/PerfNativeBcov2Arm32B3Check.hs": [
        "agreementMoves", "agreementUnwind", "agreementElf",
        "agreementOracle", "agreementRunner",
    ],
}

#: Benchmark/workload literals that the slice must not ADD
#: (INV-QUAL-006: zero benchmark-name special-casing). Scanned on
#: added lines only: pre-existing program names are untouched.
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
#: (INV-QUAL-006: zero new flags). Scanned on added lines only.
BANNED_TOGGLES = (
    "getEnv",
    "lookupEnv",
    "getArgs",
    "getOpt",
    "System.Environment",
    "System.Console.GetOpt",
)

#: Exact expected tally of the Haskell check binary.
EXPECTED_DONE = "DONE 10984 0"


def run(cmd: list[str], **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, capture_output=True, text=True, **kwargs)


def git_head_text(rel: str) -> str | None:
    proc = run(["git", "show", f"HEAD:{rel}"], cwd=str(REPO))
    if proc.returncode != 0:
        return None
    return proc.stdout


def git_added_lines(paths: list[str]) -> str:
    proc = run(["git", "diff", "--"] + paths, cwd=str(REPO))
    assert proc.returncode == 0, proc.stderr
    return "\n".join(
        line[1:]
        for line in proc.stdout.splitlines()
        if line.startswith("+") and not line.startswith("+++")
    )


def build_and_run_check() -> tuple[int, str, str]:
    """Build the check binary (warning-clean) and run it.

    Returns (build_rc, build_stderr, gate_stdout). Raises on
    environment failures so missing toolchains never read as green.
    """
    import os

    ghc = os.environ.get(
        "PINNED_GHC",
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc",
    )
    with tempfile.TemporaryDirectory() as tmp:
        objdir = str(Path(tmp) / "obj")
        os.makedirs(objdir, exist_ok=True)
        outbin = str(Path(tmp) / "perf-native-bcov2-arm32-b3-check")
        build = run(
            [
                ghc, "--make", "-O0", "-Wall", "-Werror",
                "-Wincomplete-patterns", "-threaded", "-rtsopts",
                "-hide-all-packages", "-package", "base",
                "-package", "bytestring", "-package", "containers",
                "-inative-hs/codegen",
                "-main-is", "Main",
                "native-hs/codegen/PerfNativeBcov2Arm32B3Check.hs",
                "-outputdir", objdir, "-o", outbin,
            ],
            cwd=str(REPO),
        )
        if build.returncode != 0:
            return (build.returncode, build.stderr, "")
        gate = run(
            [outbin, "+RTS", "-N2", "-M1024m", "-RTS"], cwd=str(REPO)
        )
        return (0, "", gate.stdout + gate.stderr)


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
            if rel == "tests/bench/test_perf_native_bcov2_arm32_b3_triad.py":
                continue
            with self.subTest(path=rel):
                text = (REPO / rel).read_text()
                for helper in helpers:
                    self.assertIn(helper, text)

    def test_helpers_absent_at_head(self) -> None:
        for rel, helpers in B3_HELPERS.items():
            if rel.endswith("PerfNativeBcov2Arm32B3Check.hs"):
                with self.subTest(path=rel):
                    self.assertIsNone(git_head_text(rel))
                continue
            with self.subTest(path=rel):
                old = git_head_text(rel)
                self.assertIsNotNone(old, f"{rel} is not tracked at HEAD")
                assert old is not None
                for helper in helpers:
                    self.assertNotIn(helper, old)

    def test_commit_scope_is_owned_only(self) -> None:
        proc = run(
            [
                "git", "status", "--porcelain", "--untracked-files=no",
                "--", "jvm", "native-hs", "scripts", "tests",
            ],
            cwd=str(REPO),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        touched: set[str] = set()
        for line in proc.stdout.splitlines():
            line = line.rstrip()
            if not line:
                continue
            rest = line[3:]
            if " -> " in rest:
                rest = rest.split(" -> ", 1)[1]
            touched.add(rest.strip().strip('"'))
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

    def test_no_benchmark_literals_added(self) -> None:
        added = git_added_lines(
            [rel for rel in sorted(OWNED) if rel.endswith(".hs")]
        )
        for token in BANNED_TOKENS:
            with self.subTest(token=token):
                self.assertNotIn(token, added)

    def test_no_new_toggle_mechanisms(self) -> None:
        added = git_added_lines(
            [rel for rel in sorted(OWNED) if rel.endswith(".hs")]
        )
        for toggle in BANNED_TOGGLES:
            with self.subTest(toggle=toggle):
                self.assertNotIn(toggle, added)

    def test_check_binary_builds_and_passes(self) -> None:
        build_rc, build_err, gate_out = build_and_run_check()
        self.assertEqual(build_rc, 0, build_err)
        match = re.search(r"DONE (\d+) (\d+)", gate_out)
        self.assertIsNotNone(match, gate_out)
        assert match is not None
        self.assertGreater(int(match.group(1)), 0)
        self.assertEqual(int(match.group(2)), 0)

    def test_exact_tally_pins_all_legs(self) -> None:
        _, _, gate_out = build_and_run_check()
        self.assertIn(EXPECTED_DONE, gate_out)


class NegativeTest(unittest.TestCase):
    """Refusals stay fail-closed; slice hygiene holds."""

    def test_refusal_legs_all_pass(self) -> None:
        _, _, gate_out = build_and_run_check()
        self.assertNotIn("FAIL", gate_out)
        self.assertRegex(gate_out, r"DONE \d+ 0")

    def test_triad_hygiene(self) -> None:
        text = TRIAD.read_text()
        self.assertTrue(
            text.startswith("from __future__ import annotations"),
            "triad must start with the future import",
        )
        self.assertNotIn("git " + "stash", text)


if __name__ == "__main__":
    unittest.main()
