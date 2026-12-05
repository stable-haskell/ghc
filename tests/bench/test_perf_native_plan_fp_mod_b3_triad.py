from __future__ import annotations

"""B3 native plan Fp/Mod perf triad (Batch 135).

Covers ``native-hs/plan/`` Float / Double / Fp / Char / Sized plus the
remaining ``Module*`` lowering ``O(N log N)`` optimization: order-preserving
``ordNubOn`` dedup over key types without ``Ord``, strict ``Map``/``Set``
single-build indexes, fused ``concat`` code spines and difference-list
reference walks, with byte-identical deterministic output and zero new flags.
"""

import re
import shutil
import subprocess
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PLAN = REPO / "native-hs" / "plan"

OWNED = [
    "native-hs/plan/CharChr.hs",
    "native-hs/plan/CharOrd.hs",
    "native-hs/plan/CharPredicate.hs",
    "native-hs/plan/CharPredicateLiteral.hs",
    "native-hs/plan/DoubleAdd.hs",
    "native-hs/plan/DoubleDiv.hs",
    "native-hs/plan/DoubleMul.hs",
    "native-hs/plan/DoubleSubLiteral.hs",
    "native-hs/plan/FloatAdd.hs",
    "native-hs/plan/FloatDiv.hs",
    "native-hs/plan/FloatMul.hs",
    "native-hs/plan/FloatSubLiteral.hs",
    "native-hs/plan/FpCompare.hs",
    "native-hs/plan/FpConvert.hs",
    "native-hs/plan/FpNegate.hs",
    "native-hs/plan/FpSubtract.hs",
    "native-hs/plan/ModuleApplyTailLower.hs",
    "native-hs/plan/ModuleBoxedDoubleCaseLower.hs",
    "native-hs/plan/ModuleBoxedFpCaseLower.hs",
    "native-hs/plan/ModuleBoxedWordCall.hs",
    "native-hs/plan/ModuleClosedLiteralCafPlan.hs",
    "native-hs/plan/ModuleConstructorWorkerPlan.hs",
    "native-hs/plan/ModuleDoubleFmaCallLower.hs",
    "native-hs/plan/ModuleFpFmaCallLower.hs",
    "native-hs/plan/ModuleGlobalRefs.hs",
    "native-hs/plan/ModuleLazyListTakePlan.hs",
    "native-hs/plan/ModuleLocalFunctionInfo.hs",
    "native-hs/plan/ModuleNestedCaseLower.hs",
    "native-hs/plan/ModuleParkedInputForeign.hs",
    "native-hs/plan/ModuleParkedInputLower.hs",
    "native-hs/plan/ModuleRefCaseLower.hs",
    "native-hs/plan/ModuleRefTailLower.hs",
    "native-hs/plan/ModuleScaffold.hs",
    "native-hs/plan/ModuleSchedSeq.hs",
    "native-hs/plan/ModuleTailLower.hs",
    "native-hs/plan/SizedIntArithmeticLiteral.hs",
    "native-hs/plan/SizedIntCast.hs",
    "native-hs/plan/SizedIntNegate.hs",
    "native-hs/plan/SizedIntShift.hs",
    "native-hs/plan/SizedWordArithmeticLiteral.hs",
    "native-hs/plan/SizedWordBit.hs",
    "native-hs/plan/SizedWordCast.hs",
    "native-hs/plan/SizedWordComplement.hs",
    "native-hs/plan/SizedWordShift.hs",
    "native-hs/plan/StaticImportSource.hs",
    "native-hs/plan/PerfNativePlanFpModB3Check.hs",
    "tests/bench/test_perf_native_plan_fp_mod_b3_triad.py",
]

CHECK_SRC = PLAN / "PerfNativePlanFpModB3Check.hs"

GHC = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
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
    assert "B3 Plan Fp Mod Perf" in text
    count = len(re.findall(r"See Note \[B3 Plan Fp Mod Perf\]", text))
    assert count >= 25, f"expected >=25 See Note references, got {count}"


def test_positive_index_helpers_present():
    text = owned_text()
    for token in [
        "ordNubOn",
        "ordNubIdent",
        "astIdentKey",
        "AstIdentKey",
        "tagKey",
        "TailIndex",
        "tailIndexOf",
        "RefIndex",
        "refIndexOf",
        "RefDocIndex",
        "SchedScope",
        "scopeFrom",
        "extendScope",
        "SchedDocIndex",
        "RefCaseIndex",
        "refCaseIndexOf",
        "ParkedActualEnv",
        "PlacedGroups",
        "hideMethods",
        "altsByIdent",
    ]:
        assert token in text, f"missing B3 helper {token}"


def test_positive_containers_and_concat_used():
    text = owned_text()
    assert "Data.Set" in text
    assert "Data.Map.Strict" in text
    assert "concat" in text


def test_positive_check_binary_builds_and_passes(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-fp-mod-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    assert "FAIL" not in stdout
    assert "DONE perf-native-plan-fp-mod-b3" in stdout
    passed = sum(1 for line in stdout.splitlines() if line.startswith("PASS "))
    assert passed >= 26, f"expected >=26 passing legs, got {passed}"


def test_positive_check_deterministic(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-fp-mod-b3-check"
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
            assert "length (nub" not in code, f"{name}:{i} keeps length (nub ..)"
            assert "sort (nub" not in code, f"{name}:{i} keeps sort (nub ..)"


def test_negative_no_growing_elem_probes():
    bad_snippets = [
        "`elem` scope",
        "`elem` table",
        "`elem` statics",
        "`elem` imports",
        "`notElem` seen",
    ]
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            for bad in bad_snippets:
                assert bad not in code, f"{name}:{i} keeps growing probe {bad}"


def test_negative_check_refuses_nub_regression(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-fp-mod-b3-check"
    build_check(binary, tmp_path / "obj")
    root = tmp_path / "regress"
    dest = root / "native-hs" / "plan"
    dest.mkdir(parents=True)
    poisoned = "native-hs/plan/ModuleGlobalRefs.hs"
    for name in SLICE_SOURCES:
        if name == "native-hs/plan/PerfNativePlanFpModB3Check.hs":
            continue
        src = REPO / name
        if src.is_file():
            shutil.copy(src, root / name)
    with open(dest / "ModuleGlobalRefs.hs", "a") as handle:
        handle.write("\nregressNub xs = nub xs\n")
    assert poisoned is not None
    proc = subprocess.run(
        [str(binary), str(root)], capture_output=True, text=True, timeout=300
    )
    assert proc.returncode != 0, "check accepted a reintroduced nub"
    assert "FAIL hygiene-no-nub" in proc.stdout


def test_negative_check_refuses_corrupt_context(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-fp-mod-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    refused = [
        line
        for line in stdout.splitlines()
        if line.startswith("PASS negative-context-")
    ]
    assert len(refused) >= 8, f"expected >=8 refusal legs passing, got {len(refused)}"


# ------------------------------------------------------------------
# Regression legs: contracts, refusal strings and tree hygiene hold.
# ------------------------------------------------------------------


def test_regression_refusal_strings_stable():
    ref_tail = read_owned("native-hs/plan/ModuleRefTailLower.hs")
    for token in [
        "ref tables duplicate an identity in ",
        "ref tables carry the erased void# in imports",
        "ref tables name an imports identity outside the document externals: ",
        "ref tail static kinds duplicate an identity",
        "ref tail placement declares an identity more than once",
        "ref tail import decl declares an identity more than once",
        "ref tail import info declares an identity more than once",
    ]:
        assert token in ref_tail, f"refusal string drifted: {token}"


def test_regression_global_refs_contract():
    refs = read_owned("native-hs/plan/ModuleGlobalRefs.hs")
    for token in [
        "caseGlobalRefs",
        "ordNubOn LM.identityKey",
        "bindingKey",
        "collect",
        "nodeKeys",
    ]:
        assert token in refs, f"global-refs contract drifted: {token}"


def test_regression_owned_files_exist():
    for name in OWNED:
        assert (REPO / name).is_file(), f"missing owned file {name}"


def test_regression_check_source_pins():
    check = CHECK_SRC.read_text()
    assert "DONE perf-native-plan-fp-mod-b3" in check
    assert "hygiene-no-nub" in check
    assert "hygiene-no-elemIndex" in check
    assert "positive-refs-dedup-first-occurrence" in check
    assert "negative-context-unknown-external" in check
    for token in ["ordNubOn", "RefIndex", "SchedScope", "RefCaseIndex", "PlacedGroups"]:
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
