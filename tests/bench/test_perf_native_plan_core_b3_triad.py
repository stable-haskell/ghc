from __future__ import annotations

"""B3 native plan-core perf triad (Batch 134).

Covers ``native-hs/plan/`` core admission, collection, lowering and
module-envelope ``O(N log N)`` optimization: ``Builder``/``ShowS``
single-pass rendering, strict ``Map``/``IntMap``/``Set`` pools and
one-pass builders, with byte-identical deterministic output and zero
new flags.
"""

import re
import subprocess
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PLAN = REPO / "native-hs" / "plan"

OWNED = [
    "native-hs/plan/FinishedBodyAdapter.hs",
    "native-hs/plan/FinishedMethod.hs",
    "native-hs/plan/ModuleBody.hs",
    "native-hs/plan/ModuleBodyLiteralPool.hs",
    "native-hs/plan/ModuleCandidateRequest.hs",
    "native-hs/plan/ModuleCollection.hs",
    "native-hs/plan/ModuleEnvelope.hs",
    "native-hs/plan/ModulePrivateInfo.hs",
    "native-hs/plan/ModuleProduce.hs",
    "native-hs/plan/ModuleRequest.hs",
    "native-hs/plan/NativePlanAuto.hs",
    "native-hs/plan/PlanAdmission.hs",
    "native-hs/plan/PlanCollection.hs",
    "native-hs/plan/PlanLower.hs",
    "native-hs/plan/PlanModel.hs",
    "native-hs/plan/PlanRoute.hs",
    "native-hs/plan/PerfNativePlanCoreB3Check.hs",
    "tests/bench/test_perf_native_plan_core_b3_triad.py",
]

CHECK_SRC = PLAN / "PerfNativePlanCoreB3Check.hs"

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
    total = re.search(r"PerfNativePlanCoreB3Check: (\d+) checks passed", stdout)
    assert b3 is not None, "missing B3CHECK summary line"
    assert total is not None, "missing PerfNativePlanCoreB3Check summary line"
    return int(b3.group(1)), int(b3.group(2)), int(b3.group(3)), int(total.group(1))


# ------------------------------------------------------------------
# Positive (+) legs: every new B3 shape is present and pinned.
# ------------------------------------------------------------------


def test_positive_b3_notes_present():
    text = owned_text()
    for note in [
        "B3 Native Plan Core Perf",
        "B3 Lower Single-Pass Code Builder",
        "B3 Collection Single-Pass Encoding",
        "B3 Admission Map Environment",
        "B3 Route Single-Pass Partition",
        "B3 Auto Single-Pass Reconciliation",
        "B3 Body Single-Pass Validation",
        "B3 Literal Pool Grouping",
        "B3 Candidate Scope Set",
        "B3 Request Key Sets",
        "B3 Finished Single-Pass Keys",
        "B3 Collection Set Probes",
        "B3 Envelope Set Pools",
        "B3 Produce Key Pools",
        "B3 Private Refs Set",
        "B3 Adapter Single-Pass Max",
    ]:
        assert note in text, f"missing {note}"


def test_positive_builders_and_sets_present():
    text = owned_text()
    for token in [
        "renderJsonBuilder",
        "escapeJsonBuilder",
        "joinWithBuilder",
        "sortNubAsc",
        "exactKeysSet",
        "isSortedUniqueSet",
        "intersectAllSet",
        "insertSortedUnique",
        "evalArithD",
        "evalBinD",
        "intersectSorted",
        "codeBuilder",
        "lastTwoIsReturn2",
        "quoteBuilder",
        "SatEnv",
        "satKey",
        "extendSatEnv",
        "lookupSatEnv",
        "partitionOutcomes",
        "dupKeysSet",
        "hasNoDupsOnSet",
        "recordedClassMap",
        "projectionCountMap",
        "memberPoolSet",
        "ctorPoolMap",
        "checkKeysSet",
        "uniqueLabelsSet",
        "requireMemberSet",
        "groupUsesByIndex",
        "ScopeSet",
        "scopeFrom",
        "extendScope",
        "checkExactKeysSet",
        "nubIdentities",
        "closedLetRefsSet",
        "nubIdentKeyed",
        "caseCalleeSet",
        "uniqueKeysSet",
        "poolSet",
        "hasNoDupsOn",
        "proofFieldMap",
        "validateStaticArgSets",
        "sameMultiset",
        "allDistinct4",
        "bodyMaxLocalsFold",
        "ctorKeySet",
        "placedMap",
        "sibMap",
    ]:
        assert token in text, f"missing B3 helper {token}"


def test_positive_showS_and_containers_used():
    text = owned_text()
    assert "ShowS" in text
    assert "Data.Set" in text
    assert "Data.Map.Strict" in text
    assert "Data.IntMap.Strict" in text


def test_positive_check_binary_builds_and_passes(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-core-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    assert "FAIL" not in stdout
    passed, failed, refusals, total = parse_summary(stdout)
    assert failed == 0
    assert passed >= 100, f"expected >=100 passing legs, got {passed}"
    assert total >= 100, f"expected >=100 total legs, got {total}"
    assert refusals >= 15, f"expected >=15 refusal legs, got {refusals}"


def test_positive_check_deterministic(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-core-b3-check"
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


def test_negative_no_sort_nub_rescans():
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            assert "sort (nub" not in code, f"{name}:{i} keeps sort (nub ..)"
            assert "length (nub" not in code, f"{name}:{i} keeps length (nub ..)"
            assert "nub labels ==" not in code, f"{name}:{i} keeps nub labels =="
            assert re.search(r"\bnub\b", code) is None, f"{name}:{i} keeps nub"


def test_negative_no_nested_pool_scans():
    bad_snippets = [
        "reverse (take 2 (reverse",
        "payloads !!",
        "lookup ident env",
        "`elem` providedIds",
        "`elem` importIds",
        "`notElem` sibPool",
        "`elem` map fst env",
    ]
    for name in SLICE_SOURCES:
        for i, code in enumerate(code_lines(name), 1):
            for bad in bad_snippets:
                assert bad not in code, f"{name}:{i} keeps nested scan {bad}"


def test_negative_render_uses_builders():
    model = read_owned("native-hs/plan/PlanModel.hs")
    assert "\njoinWith :: String -> [String] -> String" not in model
    assert "\nescapeChar :: Char -> String" not in model
    assert "\nescapeJson :: String -> String" not in model
    assert "renderJsonBuilder" in model
    assert "escapeJsonBuilder" in model


def test_negative_check_refuses_corrupt(tmp_path):
    binary = tmp_path / "bin" / "perf-native-plan-core-b3-check"
    build_check(binary, tmp_path / "obj")
    stdout = run_check(binary)
    refused_lines = [line for line in stdout.splitlines() if line.startswith("PASS") and ("refus" in line or "mismatch" in line or "empty" in line or "duplicate" in line or "skew" in line or "unknown" in line or "missing" in line or "stale" in line or "single plan" in line or "three plans" in line or "hash mismatch" in line)]
    assert len(refused_lines) >= 10, f"expected >=10 refusal legs passing, got {len(refused_lines)}"


# ------------------------------------------------------------------
# Regression legs: contracts, exports and tree hygiene hold.
# ------------------------------------------------------------------


def test_regression_export_lists_preserved():
    plan_model = read_owned("native-hs/plan/PlanModel.hs")
    for token in ["validatePlan", "renderJson", "planGate", "exactReserved", "checkSlots"]:
        assert token in plan_model
    plan_lower = read_owned("native-hs/plan/PlanLower.hs")
    for token in ["lowerMvpWorker", "lowerEqualWorker", "emitAdmission", "resolveOperand"]:
        assert token in plan_lower
    plan_collection = read_owned("native-hs/plan/PlanCollection.hs")
    for token in ["makePlanPair", "pairPlans", "encodePlanPair"]:
        assert token in plan_collection
    plan_route = read_owned("native-hs/plan/PlanRoute.hs")
    for token in ["routeWorker", "classifyWorker", "negateLaneFor", "partitionOutcomes"]:
        assert token in plan_route
    collection = read_owned("native-hs/plan/ModuleCollection.hs")
    for token in ["nativeUniqueAdmitted", "collectionPlacements", "validateSpecialModule", "validateRoutedRequest", "allDistinct4"]:
        assert token in collection
    request = read_owned("native-hs/plan/ModuleRequest.hs")
    for token in ["validateSourceModuleRequest", "validateBodyAlt", "decodeModuleRequest"]:
        assert token in request
    finished = read_owned("native-hs/plan/FinishedMethod.hs")
    for token in ["decodeFinishedMethod", "validateFinishedMethod", "encodeFinishedMethod"]:
        assert token in finished


def test_regression_owned_files_exist():
    for name in OWNED:
        assert (REPO / name).is_file(), f"missing owned file {name}"


def test_regression_check_source_pins():
    check = CHECK_SRC.read_text()
    assert "PerfNativePlanCoreB3Check: " in check
    assert "B3CHECK pass=" in check
    assert CHECK_FLAGS == ["-O1", "-Wall", "-Werror", "-Wincomplete-patterns"]
    for token in ["renderJsonBuilder", "sortNubAsc", "evalArithD", "lastTwoIsReturn2", "partitionOutcomes", "groupUsesByIndex", "sameMultiset", "bodyMaxLocalsFold"]:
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
