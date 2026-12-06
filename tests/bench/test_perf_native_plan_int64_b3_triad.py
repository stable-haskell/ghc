from __future__ import annotations

"""B3 native plan Int64 single-pass perf triad.

Covers the ``native-hs/plan/`` Int/Int64 fused single-pass validators
(``Note [B3 Native Plan Int64 Perf]`` in ``Int64Arithmetic.hs``):
``canonicalOrd``, ``int64TextBounds``, ``canonicalMethod``,
``bankLabel``, ``canonicalLabel``, ``int64LiteralBounds``, shift-count
``canonical``, early-exit ``hasNoDupsOn``/``hasNoDupsOnShow`` and the
bounded ``length (take (k+1))`` pre-parse bounds, with byte-identical
verdicts, outputs and error strings, plus an ``O(N)`` scaling leg and
the owned-files scope guard.
"""

import glob
import os
import re
import subprocess
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PLAN = REPO / "native-hs" / "plan"

OWNED = [
    "native-hs/plan/Int1632Arithmetic.hs",
    "native-hs/plan/Int1632Predicate.hs",
    "native-hs/plan/Int64Arithmetic.hs",
    "native-hs/plan/Int64ArithmeticLiteral.hs",
    "native-hs/plan/Int64CaseTree.hs",
    "native-hs/plan/Int64Chain.hs",
    "native-hs/plan/Int64EqualityCase.hs",
    "native-hs/plan/Int64Negate.hs",
    "native-hs/plan/Int64OrderCase.hs",
    "native-hs/plan/Int64Predicate.hs",
    "native-hs/plan/Int64PredicateLiteral.hs",
    "native-hs/plan/Int64QuotRem.hs",
    "native-hs/plan/Int64Shift.hs",
    "native-hs/plan/Int64ShiftLiteral.hs",
    "native-hs/plan/Int64ToInt.hs",
    "native-hs/plan/Int64Word64Cast.hs",
    "native-hs/plan/Int8Arithmetic.hs",
    "native-hs/plan/Int8Predicate.hs",
    "native-hs/plan/IntArithmetic.hs",
    "native-hs/plan/IntArithmeticLiteral.hs",
    "native-hs/plan/IntBit.hs",
    "native-hs/plan/IntBitCaseTree.hs",
    "native-hs/plan/IntBitLiteral.hs",
    "native-hs/plan/IntCaseTree.hs",
    "native-hs/plan/IntChain.hs",
    "native-hs/plan/IntChainThree.hs",
    "native-hs/plan/IntComplement.hs",
    "native-hs/plan/IntJoin.hs",
    "native-hs/plan/IntNarrow.hs",
    "native-hs/plan/IntNegate.hs",
    "native-hs/plan/IntNonTailCallFrame.hs",
    "native-hs/plan/IntNonTailCallFrameFamily.hs",
    "native-hs/plan/IntNonTailCallShape.hs",
    "native-hs/plan/IntOrderCase.hs",
    "native-hs/plan/IntPredicate.hs",
    "native-hs/plan/IntPredicateLiteral.hs",
    "native-hs/plan/IntPrimitiveCase.hs",
    "native-hs/plan/IntQuotRem.hs",
    "native-hs/plan/IntShift.hs",
    "native-hs/plan/IntShiftLiteral.hs",
    "native-hs/plan/IntTailCall.hs",
    "native-hs/plan/IntToInt64.hs",
    "native-hs/plan/PerfNativePlanInt64B3Check.hs",
    "tests/bench/test_perf_native_plan_int64_b3_triad.py",
]

CHECK_SRC = PLAN / "PerfNativePlanInt64B3Check.hs"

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


def resolve_ghc() -> str:
    """Preflight: pinned oracle GHC, else Makefile default, else store scan."""
    candidates = []
    env_ghc = os.environ.get("GHC")
    if env_ghc:
        candidates.append(env_ghc)
    pinned = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
    candidates.append(pinned)
    candidates.append("/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-ghc-jvm-native-oracle-9.14/bin/ghc")
    candidates.append("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
    for path in candidates:
        if path and Path(path).is_file():
            return path
    found = sorted(glob.glob("/nix/store/*ghc-9.14.1/bin/ghc"))
    assert found, "no pinned GHC 9.14.1 in /nix/store (preflight)"
    return found[0]


def read_owned(name: str) -> str:
    return (REPO / name).read_text()


def owned_text() -> str:
    return "\n".join(read_owned(name) for name in OWNED if name.endswith(".hs"))


# Slice sources only: the B3 check binary has no multi-pass formulas left
# to scan, so negative scans must not fire on it.
SLICE_SOURCES = [name for name in OWNED if name.endswith(".hs") and not name.endswith("B3Check.hs")]


def slice_text() -> str:
    return "\n".join(read_owned(name) for name in SLICE_SOURCES)


def code_lines(name: str) -> list[str]:
    return [line.split("--")[0] for line in read_owned(name).splitlines()]


def build_check(binary: Path, objdir: Path) -> None:
    binary.parent.mkdir(parents=True, exist_ok=True)
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = (
        [resolve_ghc(), "--make"]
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


def strip_scaling(stdout: str) -> str:
    return "\n".join(line for line in stdout.splitlines() if not line.startswith("SCALING "))


def parse_summary(stdout: str) -> tuple[int, int, int, int]:
    b3 = re.search(r"B3CHECK pass=(\d+) fail=(\d+) refusals=(\d+)", stdout)
    total = re.search(r"PerfNativePlanInt64B3Check: (\d+) checks passed", stdout)
    assert b3 is not None, "missing B3CHECK summary line"
    assert total is not None, "missing PerfNativePlanInt64B3Check summary line"
    return int(b3.group(1)), int(b3.group(2)), int(b3.group(3)), int(total.group(1))


def parse_scaling(stdout: str) -> tuple[float, float, float]:
    line = next(line for line in stdout.splitlines() if line.startswith("SCALING "))
    match = re.search(r"smallMs=([0-9.eE+-]+) bigMs=([0-9.eE+-]+) ratio=([0-9.eE+-]+)", line)
    assert match is not None, "missing SCALING measurement line"
    return float(match.group(1)), float(match.group(2)), float(match.group(3))


# ------------------------------------------------------------------
# Positive (+) legs: every new B3 shape is present and pinned.
# ------------------------------------------------------------------


def test_positive_b3_note_present():
    text = owned_text()
    assert "Note [B3 Native Plan Int64 Perf]" in text
    anchor = read_owned("native-hs/plan/Int64Arithmetic.hs")
    assert anchor.count("Note [B3 Native Plan Int64 Perf]") >= 2
    pointed = sum(1 for name in SLICE_SOURCES if "See Note [B3 Native Plan Int64 Perf]" in read_owned(name))
    assert pointed >= 39, f"expected >=39 files citing the B3 note, got {pointed}"


def test_positive_b3_helpers_present():
    text = owned_text()
    for token in [
        "hasNoDupsOn",
        "hasNoDupsOnShow",
        "canonicalOrd",
        "int64TextBounds",
        "canonicalMethod",
        "canonicalLabel",
        "bankLabel",
        "int64LiteralBounds",
        "countDigits",
        "withinBounds",
        "assemblePlan",
        "emitTreeD",
    ]:
        assert token in text, f"missing B3 helper {token}"


def test_positive_strict_single_pass_shapes():
    text = owned_text()
    assert "in n' `seq` go n' rest" in text or "in n' `seq`" in text
    assert text.count("`seq` go n' rest") >= 10
    assert "Set.member" in text
    assert "Set.insert" in text


def test_positive_check_binary_builds_and_passes(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-int64-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    assert "FAIL" not in stdout
    passed, failed, refusals, total = parse_summary(stdout)
    assert failed == 0
    assert passed >= 140, f"expected >=140 passing legs, got {passed}"
    assert total >= 140, f"expected >=140 total legs, got {total}"
    assert refusals >= 60, f"expected >=60 refusal legs, got {refusals}"


def test_positive_check_deterministic(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-int64-b3-check"
    build_check(binary, tmp_path / "obj")
    assert strip_scaling(run_check(binary)) == strip_scaling(run_check(binary))


def test_positive_scaling_is_linear(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-int64-b3-check"
    build_check(binary, tmp_path / "obj")
    small_ms, big_ms, ratio = parse_scaling(run_check(binary))
    assert small_ms >= 0.0 and big_ms >= 0.0
    # 8x input growth must stay comfortably below quadratic (~64x).
    assert ratio < 12.0, f"expected linear scaling ratio < 12, got {ratio}"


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
# Negative (-) legs: multi-pass idioms are gone from the hot paths.
# ------------------------------------------------------------------


def test_negative_no_nub_rescans():
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            assert "sort (nub" not in code, f"{name}:{i} keeps sort (nub ..)"
            assert "length (nub" not in code, f"{name}:{i} keeps length (nub ..)"
            assert re.search(r"\bnub\b", code) is None, f"{name}:{i} keeps nub"


def test_negative_no_multipass_validators():
    bad_snippets = [
        "length digits <= 10 && all asciiDigit digits",
        "length digits <= 20 && all ",
        "length (take 11 digits)",
        "length (take 21 text)",
        "length digits <= 2 && canonical digits",
        "Set.size (Set.fromList xs)",
        "Set.size (Set.fromList (map show",
    ]
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            for bad in bad_snippets:
                assert bad not in code, f"{name}:{i} keeps multi-pass idiom {bad}"


def test_negative_no_quadratic_scans():
    bad_snippets = [
        "lookup ident env",
        "lookup ident environment",
        "`elem` map fst env",
        "`notElem` map fst environment",
        "`notElem` seenLocals",
        "`elem` names)",
        "`elem` allowed)",
        "`elem` [\"entity\"",
        "`elem` [\"current\"",
        "`elem` [\"current\",\"dont-care\"]",
        "elem ccs [",
        "lookup \"ord\" fields",
        "lookup \"unit\" fields",
        "sort names ==",
    ]
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            for bad in bad_snippets:
                assert bad not in code, f"{name}:{i} keeps nested scan {bad}"


def test_negative_code_uses_single_pass_builders():
    bad_snippets = [
        "++ emitTree",
        "++ readBank",
        "++ tailCode",
        "++ scrutinee",
        "++ signMasks",
        "++ magnitudes",
        "++ resultSign",
        "++ sourceCode",
        "++ predicate",
        "++ loads ++",
        "++ load ++",
        "++ fallOps",
        "++ takenOps",
        "++ condFirst",
        "++ condSecond",
        "++ encodePlan",
        "++ encodeInfoDescriptor",
    ]
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            for bad in bad_snippets:
                assert bad not in code, f"{name}:{i} keeps append chain {bad}"


def test_negative_check_refuses_corrupt(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-int64-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    refused_lines = [line for line in stdout.splitlines() if line.startswith("PASS") and ("refus" in line or "non-canonical" in line or "non-digit" in line or "duplicate" in line or "leading-zero" in line or "out of range" in line or "three-digit" in line or "late duplicate" in line or "both ends" in line)]
    assert len(refused_lines) >= 40, f"expected >=40 refusal legs passing, got {len(refused_lines)}"


# ------------------------------------------------------------------
# Regression legs: contracts, exports and tree hygiene hold.
# ------------------------------------------------------------------


def test_regression_export_lists_preserved():
    arith = read_owned("native-hs/plan/Int64Arithmetic.hs")
    for token in ["projectInt64ArithmeticPlan", "hasNoDupsOn", "namesMatchSet", "identityFieldSet", "assemblePlan"]:
        assert token in arith
    case_tree = read_owned("native-hs/plan/Int64CaseTree.hs")
    for token in ["projectInt64CaseTreePlan", "Tree (..)", "checkTree", "emptyProgress", "emitTree", "emitTreeD"]:
        assert token in case_tree
    chain = read_owned("native-hs/plan/Int64Chain.hs")
    for token in ["projectChainInt64Plan", "Environment", "slotEnvFrom", "slotEnvLookup", "slotEnvInsert", "slotEnvMember"]:
        assert token in chain
    order = read_owned("native-hs/plan/IntOrderCase.hs")
    for token in ["projectOrderCasePlan", "projectNeqCasePlan", "SatEnv", "satEnvEmpty", "satEnvInsert", "satEnvLookup", "satEnvMember"]:
        assert token in order
    frame = read_owned("native-hs/plan/IntNonTailCallFrame.hs")
    for token in ["projectIntNonTailCallFrame", "encodeNonTailCallPlanBuilder", "encodeInfoDescriptorBuilder", "decodeInfoDescriptor"]:
        assert token in frame
    join = read_owned("native-hs/plan/IntJoin.hs")
    for token in ["projectIntJoinPlan", "hasNoDupsOnShow", "isReentrantCcs"]:
        assert token in join
    shift = read_owned("native-hs/plan/Int64ShiftLiteral.hs")
    for token in ["projectInt64ShiftLiteralPlan", "hasNoDupsOn", "namesMatchSet", "identityFieldSet", "assemblePlan"]:
        assert token in shift


def test_regression_error_strings_byte_identical():
    expected_errors = {
        "native-hs/plan/Int64Arithmetic.hs": [
            "operand.lit.value exceeds canonical int64 text bounds",
            "operation is not direct Int64# plusInt64#/subInt64#/timesInt64#",
        ],
        "native-hs/plan/Int64CaseTree.hs": ["literal exceeds canonical Int64 text bounds"],
        "native-hs/plan/Int64ShiftLiteral.hs": [
            "shift count is not canonical bounded ASCII decimal",
            "shift count is outside0..63",
        ],
        "native-hs/plan/IntQuotRem.hs": ["method must be canonical b<label>"],
        "native-hs/plan/IntTailCall.hs": ["caller method needs canonical b<label> and fixed banks (0,1)"],
        "native-hs/plan/Int64Chain.hs": ["operand.lit.value exceeds canonical int64 text bounds"],
    }
    for name, messages in expected_errors.items():
        text = read_owned(name)
        for message in messages:
            assert message in text, f"{name} lost error string {message!r}"


def test_regression_owned_files_exist():
    for name in OWNED:
        assert (REPO / name).is_file(), f"missing owned file {name}"


def test_regression_check_source_pins():
    check = CHECK_SRC.read_text()
    assert "PerfNativePlanInt64B3Check: " in check
    assert "B3CHECK pass=" in check
    assert "SCALING smallMs=" in check
    assert CHECK_FLAGS == ["-O1", "-Wall", "-Werror", "-Wincomplete-patterns"]
    for token in ["hasNoDupsOn", "int64TextBounds", "canonicalMethod", "canonicalLabel", "int64LiteralBounds", "bankLabel", "hasNoDupsOnShow"]:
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
