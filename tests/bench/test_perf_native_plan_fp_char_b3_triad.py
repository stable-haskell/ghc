from __future__ import annotations

"""B3 native plan Fp/Char perf triad (wt-perf-native-plan-fp-char-b3).

Covers ``native-hs/plan/`` Float / Double / Fp / Char projectors plus the
lifecycle chain/emit scope threading and finished-method validation:
single-pass ``noDupKeys`` object probes, one-traversal ``collectIdentCells``
identity extraction over ``identityKeys`` sets, fused single-pass
``canonicalOrd`` / ``canonicalMethod`` / ``canonicalNat`` /
``canonicalLabel`` / ``canonicalOrdinal`` spellings, direct multi-way
``relOfOp`` matching (no association-list rebuilds), keyed ``Map`` scope
and saturation environments, ``Set`` fingerprint/admission probes and
``concat`` code spines, with byte-identical diagnostics and zero new flags.
"""

import os
import re
import shutil
import subprocess
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PLAN = REPO / "native-hs" / "plan"

OWNED = [
    "native-hs/plan/ByteArrayLifecycleChain.hs",
    "native-hs/plan/ByteArrayLifecycleEmit.hs",
    "native-hs/plan/CharChr.hs",
    "native-hs/plan/CharOrd.hs",
    "native-hs/plan/CharPredicate.hs",
    "native-hs/plan/CharPredicateLiteral.hs",
    "native-hs/plan/DoubleAdd.hs",
    "native-hs/plan/DoubleAddLiteral.hs",
    "native-hs/plan/DoubleDiv.hs",
    "native-hs/plan/DoubleDivLiteral.hs",
    "native-hs/plan/DoubleMul.hs",
    "native-hs/plan/DoubleMulLiteral.hs",
    "native-hs/plan/DoubleSubLiteral.hs",
    "native-hs/plan/EqualProject.hs",
    "native-hs/plan/FinishedMethod.hs",
    "native-hs/plan/FloatAdd.hs",
    "native-hs/plan/FloatAddLiteral.hs",
    "native-hs/plan/FloatDiv.hs",
    "native-hs/plan/FloatDivLiteral.hs",
    "native-hs/plan/FloatMul.hs",
    "native-hs/plan/FloatMulLiteral.hs",
    "native-hs/plan/FloatSubLiteral.hs",
    "native-hs/plan/FpAbs.hs",
    "native-hs/plan/FpBitcast.hs",
    "native-hs/plan/FpCompare.hs",
    "native-hs/plan/FpCompareCase.hs",
    "native-hs/plan/FpCompareEmit.hs",
    "native-hs/plan/FpConvert.hs",
    "native-hs/plan/FpNegate.hs",
    "native-hs/plan/FpSqrt.hs",
    "native-hs/plan/FpSubtract.hs",
    "native-hs/plan/PerfNativePlanFpCharB3Check.hs",
    "tests/bench/test_perf_native_plan_fp_char_b3_triad.py",
]

CHECK_SRC = PLAN / "PerfNativePlanFpCharB3Check.hs"

GHC = os.environ.get(
    "GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
)
CHECK_FLAGS = ["-Wall", "-Werror", "-Wincomplete-patterns"]
CHECK_INCLUDE = [
    "-inative-hs/plan",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/codegen",
]


def read_owned(name: str) -> str:
    return (REPO / name).read_text()


def owned_text() -> str:
    return "\n".join(read_owned(name) for name in OWNED if name.endswith(".hs"))


# Slice sources only: the B3 check binary keeps derived assertion helpers,
# so negative scans must not fire on it.
SLICE_SOURCES = [name for name in OWNED if name.endswith(".hs") and not name.endswith("B3Check.hs")]


def slice_text() -> str:
    return "\n".join(read_owned(name) for name in SLICE_SOURCES)


def code_lines(name: str) -> list[str]:
    return [line.split("--")[0] for line in read_owned(name).splitlines()]


def build_check(binary: Path, objdir: Path) -> None:
    binary.parent.mkdir(parents=True, exist_ok=True)
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = (
        [GHC]
        + CHECK_FLAGS
        + CHECK_INCLUDE
        + [str(CHECK_SRC), "-outputdir", str(objdir), "-o", str(binary)]
    )
    proc = subprocess.run(cmd, cwd=REPO, capture_output=True, text=True, timeout=600)
    assert proc.returncode == 0, f"check build failed:\n{proc.stderr[-4000:]}"


def run_check(binary: Path, root: Path = REPO) -> str:
    proc = subprocess.run(
        [str(binary), str(root)], capture_output=True, text=True, timeout=300
    )
    assert proc.returncode == 0, (
        f"check binary failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}"
    )
    return proc.stdout


# ------------------------------------------------------------------
# Positive (+) legs: every new B3 shape is present and pinned.
# ------------------------------------------------------------------


def test_positive_b3_note_present():
    text = owned_text()
    assert "B3 Fp Char Plan Perf" in text
    count = len(re.findall(r"See Note \[B3 Fp Char Plan Perf\]", text))
    assert count >= 90, f"expected >=90 See Note references, got {count}"
    assert "Note [B3 Lifecycle Single-Pass]" in text
    assert "Note [B3 Finished Validate Perf]" in text


def test_positive_index_helpers_present():
    text = owned_text()
    for token in [
        "noDupKeys",
        "collectIdentCells",
        "identityKeys",
        "cellText",
        "globalIdentKeys",
        "localIdentKeys",
        "canonicalOrd",
        "canonicalMethod",
        "canonicalNat",
        "canonicalLabel",
        "canonicalOrdinal",
        "relOfOp",
        "laneOfFormals",
        "primSigMap",
        "primSigOf",
        "admittedFingerprintPrimopSet",
        "lifecycleAdmittedTripleSet",
        "scopeKey",
        "SatEnv",
        "satKey",
        "checkKeysSet",
        "hasNoDupsOnSet",
        "collectTargets",
        "sameMultiset",
    ]:
        assert token in text, f"missing B3 helper {token}"


def test_positive_containers_and_concat_used():
    text = owned_text()
    assert "Data.Set" in text
    assert "Data.Map.Strict" in text
    assert "concat" in text


def test_positive_check_binary_builds_and_passes(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-fp-char-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    assert "FAIL" not in stdout
    assert "DONE perf-native-plan-fp-char-b3" in stdout
    passed = sum(1 for line in stdout.splitlines() if line.startswith("PASS "))
    assert passed >= 50, f"expected >=50 passing legs, got {passed}"


def test_positive_check_deterministic(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-fp-char-b3-check"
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


def test_negative_no_nub_or_elem_index():
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            assert re.search(r"\bnub\b", code) is None, f"{name}:{i} keeps nub"
            assert re.search(r"\belemIndex\b", code) is None, f"{name}:{i} keeps elemIndex"


def test_negative_no_old_op_tables():
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            assert re.search(r"\bfloatOps\b", code) is None, f"{name}:{i} keeps floatOps"
            assert re.search(r"\bdoubleOps\b", code) is None, f"{name}:{i} keeps doubleOps"
            assert "lookup name floatOps" not in code, f"{name}:{i} keeps table lookup"
            assert "lookup name doubleOps" not in code, f"{name}:{i} keeps table lookup"


def test_negative_no_old_scope_probes():
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            assert "lookup ident scope" not in code, f"{name}:{i} keeps assoc scope scan"
            assert "`elem` admittedFingerprintPrimops" not in code, (
                f"{name}:{i} keeps linear fingerprint probe"
            )


def test_negative_check_refuses_nub_regression(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-fp-char-b3-check"
    build_check(binary, tmp_path / "obj")
    root = tmp_path / "regress"
    dest = root / "native-hs" / "plan"
    dest.mkdir(parents=True)
    poisoned = "native-hs/plan/FpCompare.hs"
    for name in SLICE_SOURCES:
        src = REPO / name
        if src.is_file():
            shutil.copy(src, root / name)
    with open(dest / "FpCompare.hs", "a") as handle:
        handle.write("\nregressNub xs = nub xs\n")
    assert poisoned is not None
    proc = subprocess.run(
        [str(binary), str(root)], capture_output=True, text=True, timeout=300
    )
    assert proc.returncode != 0, "check accepted a reintroduced nub"
    assert "FAIL hygiene-no-nub" in proc.stdout


def test_negative_check_refuses_corrupt_context(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-fp-char-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    refused = [
        line
        for line in stdout.splitlines()
        if line.startswith("PASS negative-")
    ]
    assert len(refused) >= 9, f"expected >=9 refusal legs passing, got {len(refused)}"


# ------------------------------------------------------------------
# Regression legs: contracts, refusal strings and tree hygiene hold.
# ------------------------------------------------------------------


def test_regression_refusal_strings_stable():
    compare = read_owned("native-hs/plan/FpCompare.hs")
    for token in [
        "operation is not a direct Float# predicate: ",
        "operation is not a direct Double# predicate: ",
        "worker formals are not exactly two matching [float] or [double] reps: ",
        "duplicate object key",
    ]:
        assert token in compare, f"refusal string drifted: {token}"
    finished = read_owned("native-hs/plan/FinishedMethod.hs")
    for token in [
        ": duplicated key",
        ": unknown key",
        ": missing key",
    ]:
        assert token in finished, f"refusal string drifted: {token}"


def test_regression_compare_contract():
    compare = read_owned("native-hs/plan/FpCompare.hs")
    for token in [
        "relOfOp",
        "laneOfFormals",
        "noDupKeys",
        "collectIdentCells",
        '"ltFloat#"',
        '"<##"',
    ]:
        assert token in compare, f"compare contract drifted: {token}"
    chain = read_owned("native-hs/plan/ByteArrayLifecycleChain.hs")
    assert "primSigMap" in chain
    finished = read_owned("native-hs/plan/FinishedMethod.hs")
    assert "collectTargets" in finished
    assert "sameMultiset" in finished


def test_regression_owned_files_exist():
    for name in OWNED:
        assert (REPO / name).is_file(), f"missing owned file {name}"


def test_regression_check_source_pins():
    check = CHECK_SRC.read_text()
    assert "DONE perf-native-plan-fp-char-b3" in check
    assert "hygiene-no-nub" in check
    assert "hygiene-no-elemIndex" in check
    assert "positive-rel-float-lt" in check
    assert "negative-rel-double-plus" in check
    assert "negative-keys-missing" in check
    for token in ["noDupKeys", "collectIdentCells", "SatEnv", "collectTargets"]:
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
