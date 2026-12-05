from __future__ import annotations

"""B3 native plan word-arith perf triad (Batch 135).

Covers ``native-hs/plan/Word*.hs`` (Word/Word8/Word16/Word32/Word64
arithmetic, bitops, clz/ctz/popcnt/reverse) ``O(N log N)`` optimization:
``Set`` duplicate probes, strict ``Map`` field environments, ``Set``
subset key checks, closed case-equation primop tables, ``assemble``
difference-list fragments, ``emitTreeD``, ``seenKey`` binder sets and
strict folds, with byte-identical deterministic output and zero new
flags.
"""

import re
import subprocess
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PLAN = REPO / "native-hs" / "plan"

FAMILY_A = [
    "native-hs/plan/Word1632Arithmetic.hs",
    "native-hs/plan/Word1632Predicate.hs",
    "native-hs/plan/Word64Arithmetic.hs",
    "native-hs/plan/Word64ArithmeticLiteral.hs",
    "native-hs/plan/Word64Bit.hs",
    "native-hs/plan/Word64BitLiteral.hs",
    "native-hs/plan/Word64Cast.hs",
    "native-hs/plan/Word64EqualityCase.hs",
    "native-hs/plan/Word64Not.hs",
    "native-hs/plan/Word64OrderCase.hs",
    "native-hs/plan/Word64Predicate.hs",
    "native-hs/plan/Word64PredicateLiteral.hs",
    "native-hs/plan/Word64Shift.hs",
    "native-hs/plan/Word64ShiftLiteral.hs",
    "native-hs/plan/Word8Arithmetic.hs",
    "native-hs/plan/Word8Predicate.hs",
    "native-hs/plan/WordBit.hs",
    "native-hs/plan/WordBitLiteral.hs",
    "native-hs/plan/WordCast.hs",
    "native-hs/plan/WordChain.hs",
    "native-hs/plan/WordComplement.hs",
    "native-hs/plan/WordEquality.hs",
    "native-hs/plan/WordLiteral.hs",
    "native-hs/plan/WordNarrow.hs",
    "native-hs/plan/WordOrder.hs",
    "native-hs/plan/WordOrderCase.hs",
    "native-hs/plan/WordPredicateLiteral.hs",
    "native-hs/plan/WordProject.hs",
    "native-hs/plan/WordShift.hs",
    "native-hs/plan/WordShiftLiteral.hs",
]

# Family A modules whose emission is a single literal fragment and needs
# no fragment combiner.
NO_ASSEMBLE = {
    "native-hs/plan/Word64Cast.hs",
    "native-hs/plan/Word64Not.hs",
    "native-hs/plan/WordCast.hs",
    "native-hs/plan/WordComplement.hs",
    "native-hs/plan/WordNarrow.hs",
}

CASETREE = [
    "native-hs/plan/Word64CaseTree.hs",
    "native-hs/plan/Word64BitCaseTree.hs",
    "native-hs/plan/WordBitCaseTree.hs",
    "native-hs/plan/WordCaseTree.hs",
]

KERNEL_ASM = [
    "native-hs/plan/Word64QuotRem.hs",
    "native-hs/plan/WordQuotRem.hs",
    "native-hs/plan/WordBitReverse.hs",
    "native-hs/plan/WordBitReverseWide.hs",
    "native-hs/plan/WordByteSwap.hs",
    "native-hs/plan/WordPopCount.hs",
    "native-hs/plan/WordCtz.hs",
    "native-hs/plan/WordClz16.hs",
    "native-hs/plan/WordClz8.hs",
]

KERNEL_MIN = [
    "native-hs/plan/WordBitReverseNative.hs",
    "native-hs/plan/WordClz.hs",
    "native-hs/plan/WordClz32.hs",
    "native-hs/plan/WordClz64.hs",
    "native-hs/plan/WordPrimitiveCase.hs",
]

JOIN = ["native-hs/plan/WordJoin.hs"]

OWNED = (
    FAMILY_A
    + CASETREE
    + KERNEL_ASM
    + KERNEL_MIN
    + JOIN
    + [
        "native-hs/plan/PerfNativePlanWordArithB3Check.hs",
        "tests/bench/test_perf_native_plan_word_arith_b3_triad.py",
    ]
)

# Modules exporting each projector; the check binary refuses a corrupt
# document through every one of them.
PROJECTORS = {
    "native-hs/plan/Word1632Arithmetic.hs": ["projectWord1632ArithmeticPlan"],
    "native-hs/plan/Word1632Predicate.hs": ["projectWord1632PredicatePlan"],
    "native-hs/plan/Word64Arithmetic.hs": ["projectWord64ArithmeticPlan"],
    "native-hs/plan/Word64ArithmeticLiteral.hs": ["projectWord64ArithmeticLiteralPlan"],
    "native-hs/plan/Word64Bit.hs": ["projectWord64BitPlan"],
    "native-hs/plan/Word64BitLiteral.hs": ["projectWord64BitLiteralPlan"],
    "native-hs/plan/Word64Cast.hs": ["projectWord64ToWordPlan", "projectWordToWord64Plan"],
    "native-hs/plan/Word64EqualityCase.hs": ["projectWord64EqualityCasePlan"],
    "native-hs/plan/Word64Not.hs": ["projectWord64NotPlan"],
    "native-hs/plan/Word64OrderCase.hs": ["projectWord64OrderCasePlan"],
    "native-hs/plan/Word64Predicate.hs": ["projectWord64PredicatePlan"],
    "native-hs/plan/Word64PredicateLiteral.hs": ["projectWord64PredicateLiteralPlan"],
    "native-hs/plan/Word64Shift.hs": ["projectWord64ShiftPlan"],
    "native-hs/plan/Word64ShiftLiteral.hs": ["projectWord64ShiftLiteralPlan"],
    "native-hs/plan/Word8Arithmetic.hs": ["projectWord8ArithmeticPlan"],
    "native-hs/plan/Word8Predicate.hs": ["projectWord8PredicatePlan"],
    "native-hs/plan/WordBit.hs": ["projectWordBitPlan"],
    "native-hs/plan/WordBitLiteral.hs": ["projectWordBitLiteralPlan"],
    "native-hs/plan/WordCast.hs": ["projectWord2IntPlan", "projectInt2WordPlan"],
    "native-hs/plan/WordChain.hs": ["projectChainWordPlan"],
    "native-hs/plan/WordComplement.hs": ["projectWordComplementPlan"],
    "native-hs/plan/WordEquality.hs": ["projectWordEqualityPlan"],
    "native-hs/plan/WordLiteral.hs": ["projectWordLiteralPlan"],
    "native-hs/plan/WordNarrow.hs": [
        "projectNarrow8WordPlan",
        "projectNarrow16WordPlan",
        "projectNarrow32WordPlan",
    ],
    "native-hs/plan/WordOrder.hs": ["projectWordOrderPlan"],
    "native-hs/plan/WordOrderCase.hs": ["projectWordOrderCasePlan"],
    "native-hs/plan/WordPredicateLiteral.hs": ["projectWordPredicateLiteralPlan"],
    "native-hs/plan/WordProject.hs": ["projectWordPlan"],
    "native-hs/plan/WordShift.hs": ["projectDynShiftLWordPlan", "projectDynShiftRLWordPlan"],
    "native-hs/plan/WordShiftLiteral.hs": ["projectWordShiftLiteralPlan"],
    "native-hs/plan/Word64CaseTree.hs": ["projectWord64CaseTreePlan"],
    "native-hs/plan/Word64BitCaseTree.hs": ["projectWord64BitCaseTreePlan"],
    "native-hs/plan/WordBitCaseTree.hs": ["projectWordBitCaseTreePlan"],
    "native-hs/plan/WordCaseTree.hs": ["projectWordCaseTreePlan"],
    "native-hs/plan/Word64QuotRem.hs": ["projectWord64QuotRemPlan"],
    "native-hs/plan/WordQuotRem.hs": ["projectWordQuotRemPlan"],
    "native-hs/plan/WordBitReverse.hs": ["projectWordBitReversePlan"],
    "native-hs/plan/WordBitReverseNative.hs": ["projectWordBitReverseNativePlan"],
    "native-hs/plan/WordBitReverseWide.hs": ["projectWordBitReverseWidePlan"],
    "native-hs/plan/WordByteSwap.hs": ["projectWordByteSwapPlan"],
    "native-hs/plan/WordPopCount.hs": ["projectWordPopCountPlan"],
    "native-hs/plan/WordCtz.hs": ["projectWordCtzPlan"],
    "native-hs/plan/WordClz.hs": ["projectWordClzPlan"],
    "native-hs/plan/WordClz16.hs": ["projectWordClz16Plan"],
    "native-hs/plan/WordClz32.hs": ["projectWordClz32Plan"],
    "native-hs/plan/WordClz64.hs": ["projectWordClz64Plan"],
    "native-hs/plan/WordClz8.hs": ["projectWordClz8Plan"],
    "native-hs/plan/WordJoin.hs": ["projectWordJoinPlan"],
    "native-hs/plan/WordPrimitiveCase.hs": ["projectWordPrimitiveCasePlan"],
}

CHECK_SRC = PLAN / "PerfNativePlanWordArithB3Check.hs"

GHC = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
CHECK_FLAGS = ["-O1", "-Wall", "-Werror", "-Wincomplete-patterns"]
CHECK_INCLUDE = [
    "-inative-hs/plan",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/codegen",
]
CHECK_PACKAGES = [
    "-package",
    "base",
    "-package",
    "containers",
    "-package",
    "directory",
    "-package",
    "filepath",
    "-package",
    "process",
    "-package",
    "unix",
    "-package",
    "bytestring",
    "-package",
    "text",
]


def read_owned(name: str) -> str:
    return (REPO / name).read_text()


def owned_text() -> str:
    return "\n".join(read_owned(name) for name in OWNED if name.endswith(".hs"))


# Slice sources only: the B3 check binary keeps the pre-B3 formulas as
# independent oracles, so negative scans must not fire on it.
SLICE_SOURCES = [name for name in OWNED if name.endswith(".hs") and not name.endswith("B3Check.hs")]


def slice_text() -> str:
    return "\n".join(read_owned(name) for name in SLICE_SOURCES)


def code_lines(name: str) -> list[str]:
    return [line.split("--")[0] for line in read_owned(name).splitlines()]


def build_check(binary: Path, objdir: Path) -> None:
    binary.parent.mkdir(parents=True, exist_ok=True)
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = (
        [GHC, "--make"]
        + CHECK_FLAGS
        + ["-threaded", "-rtsopts", "-hide-all-packages"]
        + CHECK_PACKAGES
        + CHECK_INCLUDE
        + [str(CHECK_SRC), "-outputdir", str(objdir), "-o", str(binary)]
    )
    proc = subprocess.run(cmd, cwd=REPO, capture_output=True, text=True, timeout=600)
    assert proc.returncode == 0, f"check build failed:\n{proc.stderr[-4000:]}"


def run_check(binary: Path) -> str:
    proc = subprocess.run([str(binary)], cwd=REPO, capture_output=True, text=True, timeout=300)
    assert proc.returncode == 0, f"check binary failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}"
    return proc.stdout


def parse_summary(stdout: str) -> tuple[int, int, int, int]:
    b3 = re.search(r"B3CHECK pass=(\d+) fail=(\d+) refusals=(\d+)", stdout)
    total = re.search(r"PerfNativePlanWordArithB3Check: (\d+) checks passed", stdout)
    assert b3 is not None, "missing B3CHECK summary line"
    assert total is not None, "missing PerfNativePlanWordArithB3Check summary line"
    return int(b3.group(1)), int(b3.group(2)), int(b3.group(3)), int(total.group(1))


# ------------------------------------------------------------------
# Positive (+) legs: every new B3 shape is present and pinned.
# ------------------------------------------------------------------


def test_positive_b3_notes_present():
    for name in SLICE_SOURCES:
        text = read_owned(name)
        assert "Note [B3 Plan Word Arith Perf]" in text, f"missing B3 note in {name}"


def test_positive_family_a_helpers_present():
    for name in FAMILY_A:
        text = read_owned(name)
        for token in ["fieldsMap", "allowedIdentityKeys", "object", "field"]:
            assert token in text, f"missing B3 helper {token} in {name}"
    for name in FAMILY_A:
        if name in NO_ASSEMBLE:
            continue
        assert "assemble" in read_owned(name), f"missing assemble in {name}"


def test_positive_containers_used():
    for name in FAMILY_A + CASETREE + JOIN:
        text = read_owned(name)
        assert "Data.Set" in text, f"missing Data.Set in {name}"
    for name in FAMILY_A:
        text = read_owned(name)
        assert "Data.Map.Strict" in text, f"missing Data.Map.Strict in {name}"


def test_positive_casetree_helpers_present():
    for name in CASETREE:
        text = read_owned(name)
        for token in ["emitTreeD", "seenKey", "assemble"]:
            assert token in text, f"missing B3 helper {token} in {name}"


def test_positive_kernel_helpers_present():
    for name in KERNEL_ASM:
        assert "assemble" in read_owned(name), f"missing assemble in {name}"
    for name in CASETREE + KERNEL_ASM + KERNEL_MIN + JOIN:
        text = read_owned(name)
        assert '== "current" ||' in text, f"missing direct ccs equality in {name}"


def test_positive_closed_tables_present():
    for name in [
        "native-hs/plan/Word1632Arithmetic.hs",
        "native-hs/plan/Word1632Predicate.hs",
        "native-hs/plan/Word8Predicate.hs",
    ]:
        text = read_owned(name)
        assert "comparison _ = Nothing" in text or "arithmetic _ = Nothing" in text, (
            f"missing closed case-equation table in {name}"
        )
    chain = read_owned("native-hs/plan/WordChain.hs")
    assert "lookupSlot" in chain and "slotEnv" in chain


def test_positive_check_binary_builds_and_passes(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-word-arith-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    assert "FAIL" not in stdout
    passed, failed, refusals, total = parse_summary(stdout)
    assert failed == 0
    assert passed >= 200, f"expected >=200 passing legs, got {passed}"
    assert total >= 200, f"expected >=200 total legs, got {total}"
    assert refusals >= 50, f"expected >=50 refusal legs, got {refusals}"


def test_positive_check_deterministic(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-word-arith-b3-check"
    build_check(binary, tmp_path / "obj")
    assert run_check(binary) == run_check(binary)


def test_positive_zero_new_flags():
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            assert re.search(r"(?:^|\s)-D[A-Z_]", code) is None, f"{name}:{i} adds a -D flag"
            assert "{-# OPTIONS" not in code, f"{name}:{i} adds an OPTIONS pragma"
    text = slice_text()
    assert "getArgs" not in text
    assert "lookupEnv" not in text
    assert "getEnv" not in text
    assert "unsafePerformIO" not in text


# ------------------------------------------------------------------
# Negative (-) legs: quadratic idioms are gone from the hot paths.
# ------------------------------------------------------------------


def test_negative_no_nub_or_elem_scans():
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            assert re.search(r"\bnub\b", code) is None, f"{name}:{i} keeps nub"
            assert "`elem`" not in code, f"{name}:{i} keeps `elem`"
            assert "`notElem`" not in code, f"{name}:{i} keeps `notElem`"
            assert re.search(r"(?<![A-Za-z_.])elem(?![A-Za-z_])", code) is None, (
                f"{name}:{i} keeps elem"
            )


def test_negative_no_quadratic_appends_or_lookups():
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            assert "(++)" not in code, f"{name}:{i} keeps (++)"
            assert re.search(r"\bconcat(Map)?\b", code) is None, f"{name}:{i} keeps concat"
            assert re.search(r"(?<![A-Za-z_.])lookup(?![A-Za-z_])", code) is None, (
                f"{name}:{i} keeps a bare lookup"
            )
            assert re.search(r"(?<![A-Za-z_.])foldl(?![A-Za-z_'])", code) is None, (
                f"{name}:{i} keeps lazy foldl"
            )


def test_negative_no_unqualified_list_imports():
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            assert "import Data.List (" not in code or "qualified" in code, (
                f"{name}:{i} adds an unqualified Data.List import"
            )


def test_negative_check_refuses_corrupt(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-word-arith-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    refused_lines = [line for line in stdout.splitlines() if line.startswith("PASS") and ("refus" in line)]
    assert len(refused_lines) >= 50, f"expected >=50 refusal legs passing, got {len(refused_lines)}"


# ------------------------------------------------------------------
# Regression legs: contracts, exports and tree hygiene hold.
# ------------------------------------------------------------------


def test_regression_export_lists_preserved():
    for name, projectors in PROJECTORS.items():
        header = read_owned(name)
        for projector in projectors:
            assert projector in header, f"missing export {projector} in {name}"
    chain = read_owned("native-hs/plan/WordChain.hs")
    assert "projectChainWordPlan" in chain


def test_regression_owned_files_exist():
    for name in OWNED:
        assert (REPO / name).is_file(), f"missing owned file {name}"


def test_regression_check_source_pins():
    check = CHECK_SRC.read_text()
    assert "PerfNativePlanWordArithB3Check: " in check
    assert "B3CHECK pass=" in check
    assert CHECK_FLAGS == ["-O1", "-Wall", "-Werror", "-Wincomplete-patterns"]
    for token in ["fieldsMap", "assemble", "seenKey", "emitTreeD", "exactKeys", "lookupSlot"]:
        assert token in check, f"check does not pin {token}"


def test_no_untouched_file_diffs():
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--untracked-files=no", "--", "jvm", "native-hs", "scripts", "tests"],
        cwd=REPO,
        capture_output=True,
        text=True,
        timeout=60,
    )
    assert proc.returncode == 0
    allowed = set(OWNED)
    touched = set()
    for line in proc.stdout.splitlines():
        stripped = line.strip()
        if not stripped:
            continue
        parts = stripped.split()
        path = parts[-1].strip('"')
        if path.startswith('"') and path.endswith('"'):
            path = path[1:-1]
        touched.add(path)
    extra = touched - allowed
    assert not extra, f"files outside the B3 slice were modified: {sorted(extra)}"
