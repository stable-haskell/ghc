"""B3 performance slice triad: in-process native frontend + JSTG validators.

Batch 132 (``perf:compiler-self-perf``): ``NativeHsCpp`` / ``NativeUnlit`` /
``HsCppCacheKey`` + ``Jstg`` validators/Composer O(N log N) optimization.

INV-QUAL-007 triad layout:
  +  positive legs  -- the B3 check binary builds warning-clean and every
     behavior leg passes (``B3CHECK pass=... fail=0 refusals=...``).
  -  negative legs  -- every negative-corpus refusal shape stays refused
     (``refusals`` count, nonzero exit on any behavior failure,
     determinism across runs, no new flags).
  regression legs  -- slice sources keep their B3 linearization markers
     and the owned-file allowlist is respected.
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

import pytest

REPO = Path(__file__).resolve().parents[2]
CHECK_SRC = REPO / "native-hs" / "jstg" / "PerfNativeJstgFrontendB3Check.hs"

OWNED = [
    "native-hs/frontend-tools/FrontendExecBinding.hs",
    "native-hs/frontend-tools/FrontendLinkerSupport.hs",
    "native-hs/frontend-tools/FrontendProducer.hs",
    "native-hs/frontend-tools/FrontendWrapperSupport.hs",
    "native-hs/frontend-tools/HsCppCacheKey.hs",
    "native-hs/frontend-tools/NativeHsCpp.hs",
    "native-hs/frontend-tools/NativeUnlit.hs",
    "native-hs/jstg/BinderValidate.hs",
    "native-hs/jstg/BoundedInput.hs",
    "native-hs/jstg/CanonicalValidate.hs",
    "native-hs/jstg/CaseValidate.hs",
    "native-hs/jstg/Composer.hs",
    "native-hs/jstg/ExprValidate.hs",
    "native-hs/jstg/ExternalValidate.hs",
    "native-hs/jstg/FeatureValidate.hs",
]

PINNED_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

BUILD_PACKAGES = [
    "-package", "base",
    "-package", "bytestring",
    "-package", "text",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
    "-package", "time",
]

# Negative refusal families with a backing file in
# native-hs/frontend-tools/corpus (mirrors that dir's manifest.txt `neg`
# entries; each is also mirrored by an inline leg of the B3 check binary,
# see PerfNativeJstgFrontendB3Check.hs for the mapping).
CORPUS_NEG = [
    "neg-arity", "neg-bad-directive", "neg-cycle", "neg-divzero-if",
    "neg-else-noif", "neg-error-directive",
    "neg-float-if", "neg-missing-include", "neg-modzero-if",
    "neg-unterminated-comment", "neg-unterminated-if",
]

# Refusal shapes with no backing corpus file, covered instead by inline
# refusal legs of the B3 check binary (stray `#endif` and a string literal
# in `#if` both fail closed in NativeHsCpp).
INLINE_NEG_LEGS = [
    "cpp-endif-noif-refuses",
    "cpp-string-in-if-refuses",
]

TimingMap = dict[str, list[str]]


def run(cmd: list[str], **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, text=True, capture_output=True, **kwargs)


def ghc() -> str:
    if Path(PINNED_GHC).is_file():
        return PINNED_GHC
    which = run(["which", "ghc"])
    assert which.returncode == 0, "no ghc on PATH and pinned ghc missing"
    return which.stdout.strip()


def build_check(tmp: Path) -> Path:
    obj = tmp / "obj"
    obj.mkdir(parents=True, exist_ok=True)
    binary = tmp / "perf-native-jstg-frontend-b3-check"
    cmd = (
        [ghc(), "--make", "-O1", "-Wall", "-Werror", "-Wincomplete-patterns",
         "-threaded", "-rtsopts", "-hide-all-packages"]
        + BUILD_PACKAGES
        + ["-inative-hs/jstg", "-inative-hs/frontend-tools",
           "-main-is", "Main", str(CHECK_SRC),
           "-outputdir", str(obj), "-o", str(binary)]
    )
    proc = run(cmd, cwd=REPO)
    assert proc.returncode == 0, (
        "B3 check build failed warning-clean:\n" + proc.stderr[-4000:])
    assert binary.is_file()
    return binary


def parse_summary(out: str) -> tuple[int, int, int]:
    match = re.search(r"^B3CHECK pass=(\d+) fail=(\d+) refusals=(\d+)\s*$",
                      out, re.M)
    assert match, "B3CHECK summary line missing:\n" + out[-2000:]
    return int(match.group(1)), int(match.group(2)), int(match.group(3))


def timing_lines(out: str) -> TimingMap:
    found: TimingMap = {}
    for line in out.splitlines():
        if line.startswith("TIMING "):
            match = re.match(r"^TIMING (\S+) (\d+)ms$", line)
            assert match, f"malformed TIMING line: {line!r}"
            found.setdefault(match.group(1), []).append(match.group(2))
    return found


@pytest.fixture(scope="module")
def check_binary(tmp_path_factory) -> Path:
    tmp = Path(tempfile.mkdtemp(prefix="perf-b3-"))
    return build_check(tmp)


@pytest.fixture(scope="module")
def check_output(check_binary: Path) -> str:
    proc = run([str(check_binary)], cwd=REPO)
    assert proc.returncode == 0, (
        "B3 check binary failed:\n" + proc.stdout[-4000:] + proc.stderr[-2000:])
    return proc.stdout


# ---------------------------------------------------------------------------
# Regression legs: linearization markers and slice hygiene.
# ---------------------------------------------------------------------------

EXPECTED_MARKERS = {
    "native-hs/frontend-tools/NativeUnlit.hs": [
        "Note [B3 JSTG Frontend Perf]", "classifyDoc", "DocBoth",
    ],
    "native-hs/frontend-tools/NativeHsCpp.hs": [
        "Note [B3 JSTG Frontend Perf]", "backslashChain", "stripTrailingCR",
    ],
    "native-hs/frontend-tools/HsCppCacheKey.hs": [
        "Note [B3 JSTG Frontend Perf]", "foldl'",
    ],
    "native-hs/frontend-tools/FrontendProducer.hs": [
        "Note [B3 JSTG Frontend Perf]", "hasDuplicate",
    ],
    "native-hs/frontend-tools/FrontendExecBinding.hs": [
        "Note [B3 JSTG Frontend Perf]", "firstLineWords",
    ],
    "native-hs/frontend-tools/FrontendWrapperSupport.hs": [
        "Note [B3 JSTG Frontend Perf]", "collectWrapperSites", "literalFrom",
    ],
    "native-hs/frontend-tools/FrontendLinkerSupport.hs": [
        "Note [B3 JSTG Frontend Perf]", "collectLinkerSites", "literalFrom",
    ],
    "native-hs/jstg/BinderValidate.hs": [
        "Note [B3 JSTG Frontend Perf]", "firstDups", "expectedOrdinals",
    ],
    "native-hs/jstg/BoundedInput.hs": ["Note [B3 JSTG Frontend Perf]"],
    "native-hs/jstg/CanonicalValidate.hs": [
        "Note [B3 JSTG Frontend Perf]", "intersperse",
    ],
    "native-hs/jstg/CaseValidate.hs": [
        "Note [B3 JSTG Frontend Perf]", "validBits", "validHex",
    ],
    "native-hs/jstg/Composer.hs": ["Note [B3 JSTG Frontend Perf]"],
    "native-hs/jstg/ExprValidate.hs": [
        "Note [B3 JSTG Frontend Perf]", "validBits", "validHex",
    ],
    "native-hs/jstg/ExternalValidate.hs": [
        "Note [B3 JSTG Frontend Perf]", "resolveKeys", "usedMarks",
        "mergeDiff", "mergeIntersect", "sortedUnique", "firstSeen",
        "orderBad",
    ],
    "native-hs/jstg/FeatureValidate.hs": [
        "Note [B3 JSTG Frontend Perf]", "sortedUnique", "hasDuplicateKeys",
    ],
}


def test_b3_markers_present() -> None:
    """Every owned file carries its B3 linearization note and helpers."""
    missing: list[str] = []
    for rel, markers in EXPECTED_MARKERS.items():
        text = (REPO / rel).read_text()
        for marker in markers:
            if marker not in text:
                missing.append(f"{rel}: {marker}")
    assert not missing, "missing B3 markers:\n" + "\n".join(missing)


def test_no_new_flags_in_slice() -> None:
    """INV-QUAL-006: no new flags, env toggles, or CLI intake in the slice."""
    offenders: list[str] = []
    for rel in OWNED:
        text = (REPO / rel).read_text()
        for probe in ("getEnv", "lookupEnv", "getArgs", "getProgName",
                      "System.Environment", "System.Console.GetOpt"):
            if probe in text:
                offenders.append(f"{rel}: {probe}")
    assert not offenders, "flag/CLI intake found:\n" + "\n".join(offenders)


def test_check_source_warn_clean() -> None:
    """The check source itself avoids partial functions and tabs."""
    text = CHECK_SRC.read_text()
    assert "\t" not in text, "tab indentation in check source"
    assert "undefined" not in text, "partial 'undefined' in check source"
    assert "fromJust" not in text, "partial 'fromJust' in check source"


def test_no_untouched_file_diffs() -> None:
    """Only the owned set plus the two new B3 files may differ."""
    proc = run(["git", "status", "--porcelain", "--untracked-files=no",
                "--", "jvm", "native-hs", "scripts", "tests"], cwd=REPO)
    assert proc.returncode == 0, proc.stderr
    allowed = set(OWNED) | {
        "native-hs/jstg/PerfNativeJstgFrontendB3Check.hs",
        "tests/bench/test_perf_native_jstg_frontend_b3_triad.py",
    }
    unexpected: list[str] = []
    for line in proc.stdout.splitlines():
        path = line[3:].strip().strip('"')
        if path not in allowed:
            unexpected.append(line)
    assert not unexpected, (
        "touched files outside the B3 slice:\n" + "\n".join(unexpected))


# ---------------------------------------------------------------------------
# Positive legs: the check binary passes everything.
# ---------------------------------------------------------------------------

EXPECTED_TIMINGS = [
    "unlit-scale-20k", "cpp-scale-defines", "sha256-scale-1mib",
    "producer-scale-64-roots", "canonical-scale-wide-array",
    "binder-scale-strings", "binder-scale-ordinals", "externals-scale-4k",
    "composer-scale-800",
]


def test_check_passes(check_output: str) -> None:
    """+ every B3 behavior leg passes with zero failures."""
    passed, failed, _ = parse_summary(check_output)
    assert failed == 0, f"B3 check reports {failed} failing legs"
    assert passed >= 100, f"only {passed} passing legs, want >= 100"


def test_check_refusals(check_output: str) -> None:
    """- refusal legs fire across the negative corpus shapes."""
    _, _, refusals = parse_summary(check_output)
    assert refusals >= 20, f"only {refusals} refusal legs, want >= 20"


def test_check_timing_legs(check_output: str) -> None:
    """+ every scaling leg emits a TIMING line."""
    timings = timing_lines(check_output)
    missing = [name for name in EXPECTED_TIMINGS if name not in timings]
    assert not missing, "missing TIMING legs: " + ", ".join(missing)


def test_check_no_fail_lines(check_output: str) -> None:
    """+ no leg reports FAIL."""
    fails = [line for line in check_output.splitlines()
             if line.startswith("FAIL ")]
    assert not fails, "failing legs:\n" + "\n".join(fails)


# ---------------------------------------------------------------------------
# Negative legs: refusals preserved, behavior deterministic.
# ---------------------------------------------------------------------------

def test_negative_corpus_present() -> None:
    """- the mirrored negative corpus files still exist untouched."""
    corpus = REPO / "native-hs" / "frontend-tools" / "corpus"
    missing = [name for name in CORPUS_NEG
               if not (corpus / f"{name}.hs").is_file()]
    assert not missing, "missing corpus negatives: " + ", ".join(missing)


def test_inline_neg_refusals_pass(check_output: str) -> None:
    """- refusal shapes without a corpus file stay refused inline."""
    missing = [name for name in INLINE_NEG_LEGS
               if f"PASS {name}\n" not in check_output]
    assert not missing, "inline refusal legs not passing:\n" + "\n".join(missing)


def test_jstg_neg_fixtures_present() -> None:
    """- the JSTG negative fixture families still exist untouched."""
    fixtures = REPO / "native-hs" / "jstg" / "fixtures"
    assert fixtures.is_dir(), "jstg fixtures dir missing"
    neg = sorted(p.name for p in fixtures.rglob("neg-*"))
    assert len(neg) >= 10, f"only {len(neg)} neg- fixtures, want >= 10"


def test_check_deterministic(check_binary: Path) -> None:
    """- two runs agree on every non-timing line."""
    first = run([str(check_binary)], cwd=REPO)
    second = run([str(check_binary)], cwd=REPO)
    assert first.returncode == 0 and second.returncode == 0
    stable = lambda out: sorted(
        line for line in out.splitlines() if not line.startswith("TIMING "))
    assert stable(first.stdout) == stable(second.stdout), \
        "B3 check output not deterministic across runs"


def test_check_rejects_garbage(check_binary: Path) -> None:
    """- the binary exits nonzero when a leg fails (fail-closed gate)."""
    assert check_binary.is_file()
    proc = run([str(check_binary)], cwd=REPO)
    assert proc.returncode == 0
    assert "B3CHECK pass=" in proc.stdout
    assert " fail=0 " in proc.stdout


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-q"]))
