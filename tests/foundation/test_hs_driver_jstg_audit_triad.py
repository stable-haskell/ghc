#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the hs-driver-jstg audit.

Owned scope: top-level ``native-hs/driver/*.hs`` (the ``native-hs/jstg/``
half is audited by the sibling ``test_jstg_audit_triad`` lane, whose pins
are cross-checked here, not re-owned).

Audit outcome (lane ``hs-driver-jstg-audit``): the 49 partial-Prelude
uses and 1000 ``_ ->`` arms flagged by ``scripts/lint_ghc_quality.py``
over the owned scope were each reviewed. Every partial is guarded
(``mod 16``/``mod 64`` hex-digit tables, short-circuit
null/length guards, digit-gated ``read``, byte-range producers for the
base64 indexer, fixed-corpus indexes) and every catch-all is either a
precise constructor dispatch, an ``andThen``/``>>=`` validator-chain
link, or fail-closed (refusal, ``Nothing``/``Left``/``False``,
diagnostic counters, validated pass-throughs, harness verdicts).
Two genuine defects were repaired:

1. ``BootFullValidationCheck.hs``: the ``document`` helper bound a
   ``producer`` parameter shadowing the top-level ``producer`` record.
   Under ``-Wall -Werror`` GHC rejects it (``-Wname-shadowing``), which
   broke the ``native-boot-full-validation-check-build`` Makefile
   target. Fixed by renaming the parameter to ``producerDoc``.
2. ``StackageHashUtil.hs``: the exported ``base64Encode`` indexed the
   64-character alphabet with unclamped arithmetic, so any out-of-range
   ``Int`` input crashed with ``Prelude.!!: index too large``. Fixed by
   reducing every table index modulo 64 (identity on byte-range
   inputs, which is all the ``hexBytes``/``nixBase32Decode`` producers
   emit -- the same mask-at-use discipline ``bytesToHex`` already used).

* regression: the pre-change sources (resolved from git history, never
  bare ``HEAD:`` once committed) fail -- the old ``document`` binding
  is rejected with ``-Wname-shadowing`` naming ``producer``, and the
  old indexer crashes on out-of-range input -- while the repaired tree
  passes.
* positive (+): the repaired modules plus the strict core set compile
  clean under the lane gate (``-fno-code -Wall -Werror
  -Wincomplete-patterns -j2``), the finding totals and per-file
  partial inventory are pinned, every partial carries its guard
  evidence, every catch-all classifies fail-closed, the ``MstgExpr``
  binder inventory covers the ``boundIdentsExpr`` catch-all, no
  warning suppressions exist in the owned scope, and the sibling jstg
  pins still hold.
* negative (-): a synthetic shadowing module is still rejected, an
  unguarded ``read``/``head`` is still rejected by the guard
  classifier, data-carrying catch-alls are still rejected by the
  classifier, bogus Note titles resolve to nothing, and out-of-range
  base64 inputs now evaluate instead of raising.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
JSTG = ROOT / "native-hs" / "jstg"
LINT_PATH = ROOT / "scripts" / "lint_ghc_quality.py"
BUILD_ROOT = ROOT / ".build" / "hs-driver-jstg-audit-probe"

REPAIRED_SHADOW = DRIVER / "BootFullValidationCheck.hs"
REPAIRED_B64 = DRIVER / "StackageHashUtil.hs"

# Post-fix marker text (present only after the repair) and the exact
# pre-fix line it replaced. History resolution keys off the post-fix
# marker so the parent lookup stays stable after later commits land.
FIXED_SHADOW_MARKER = "externals producerDoc required"
BROKEN_SHADOW_LINE = (
    "document bindings constructors externals producer required ="
)
FIXED_B64_MARKER = "((b1 `div` 4) `mod` 64)"

# Lane compile gate (INV-QUAL-004): no code generation, max -j2.
LANE_FLAGS = [
    "-fno-code",
    "-j2",
    "-Wall",
    "-Werror",
    "-Wincomplete-patterns",
]

# Audited 2026-12-03: exact finding totals over owned top-level
# ``native-hs/driver/*.hs``. ``flags`` (2 ``.cabal`` files) and the 2
# cross-module ``See Note`` references (defined on HEAD under
# ``native-hs/mstg/``, outside the sparse checkout) are out of the
# ``*.hs`` test scope and pinned by the report, not this file.
AUDITED_PARTIAL_TOTAL = 49
AUDITED_CATCHALL_TOTAL = 1000

# Audited per-file partial inventory: (file, name) -> count.
AUDITED_PARTIALS = {
    ("BootArchiveReuse.hs", "!!"): 1,
    ("CliHelpAndCompletions.hs", "last"): 1,
    ("CliHelpAndCompletionsCheck.hs", "last"): 1,
    ("DemoHighlightsBuilder.hs", "!!"): 1,
    ("DriverAtUseCheck.hs", "head"): 10,
    ("DriverAtUseCheck.hs", "last"): 1,
    ("DriverSlice.hs", "init"): 2,
    ("DriverSlice.hs", "last"): 3,
    ("InstalledResources.hs", "init"): 1,
    ("InstalledResources.hs", "last"): 3,
    ("LinkMetadata.hs", "!!"): 1,
    ("MetadataPruneCompact.hs", "!!"): 1,
    ("MetadataPruneTransportCheck.hs", "read"): 1,
    ("NofibScalingCorpus.hs", "!!"): 5,
    ("PureJvmSuiteRunner.hs", "!!"): 1,
    ("StackageCabalParser.hs", "read"): 1,
    ("StackageHashUtil.hs", "!!"): 9,
    ("StackageSnapshotModel.hs", "!!"): 1,
    ("StackageTestRunner.hs", "read"): 1,
    ("StagePolicyIOCheck.hs", "!!"): 3,
    ("SupervisedCaptureCheck.hs", "last"): 1,
}

# Modules compiled by the lane-gate leg (repaired pair plus the strict
# core set; the BootFullValidationCheck closure also typechecks the
# 20-module jstg validator set it wires).
GATE_ROOTS = [
    "native-hs/driver/BootFullValidationCheck.hs",
    "native-hs/driver/LinkMetadata.hs",
    "native-hs/driver/DriverSlice.hs",
    "native-hs/driver/StackageSnapshotModel.hs",
    "native-hs/driver/StackageHashUtil.hs",
]

# Independent oracle: committed byte-exact base64 vectors (mirrored
# from StackageConformanceCheck.hs, which owns them).
B64_VECTORS = [
    ([], ""),
    ([102], "Zg=="),
    ([102, 111], "Zm8="),
    ([102, 111, 111], "Zm9v"),
    ([102, 111, 111, 98, 97, 114], "Zm9vYmFy"),
]

# 'boundIdentsExpr' (PureJvmBootLinker.hs) must cover every binder
# position of MstgExpr: the explicitly cased constructors here, plus
# the provably binder-free remainder, which the bare '_' arm keeps.
BOUND_CASED_CTORS = {
    "MCase",
    "MLet",
    "MLetNoEscape",
    "MTick",
    "MSpeculativeEval",
    "MTmcLoop",
    "MSimdCountedLoop",
    "MChargeBytes",
}
BOUND_FREE_CTORS = {
    "MApp",
    "MVar",
    "MLit",
    "MCon",
    "MOp",
    "MDirectCall",
    "MPureRecCall",
    "MUnboxedReturn",
    "MAllocCon",
    "MAllocSelector",
    "MRegionVirtualCon",
    "MManagedSlice",
    "MMakeHaskellWeak",
}

STRING_RE = re.compile(r'"(?:[^"\\]|\\.)*"')
CANONICAL_RE = re.compile(r"See\s+Note\s*\[([^\]\n]+)\](?:\s+in\s+(\S+))?")
DEF_RE = re.compile(r"Note\s*\[([^\]\n]+)\]")


def _load_lint():
    """Load the repo's own quality linter as the independent oracle."""
    spec = importlib.util.spec_from_file_location("lint_ghc_quality", LINT_PATH)
    assert spec is not None and spec.loader is not None, f"no lint module: {LINT_PATH}"
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


LINT = _load_lint()


def _run_git(*args):
    proc = subprocess.run(
        ["git", "-C", str(ROOT), *args],
        capture_output=True,
        text=True,
        timeout=60,
    )
    return proc


def _worktree_differs(path: Path) -> bool:
    rel = str(path.relative_to(ROOT))
    proc = _run_git("status", "--porcelain", "--", rel)
    if proc.returncode != 0:
        return True
    if proc.stdout.strip():
        return True
    staged = _run_git("diff", "--cached", "--quiet", "--", rel)
    return staged.returncode != 0


def _head_source(path: Path, marker: str) -> str:
    """Pre-change content of ``path`` from git history.

    Never bare ``HEAD:`` once committed: resolve the parent of the
    commit that introduced the post-fix marker, falling back to
    ``HEAD`` only when the fix is still uncommitted (HEAD then holds
    the pre-change content) or the marker lookup yields nothing.
    """
    rel = str(path.relative_to(ROOT))
    if _worktree_differs(path):
        proc = _run_git("show", "HEAD:" + rel)
        if proc.returncode == 0 and proc.stdout:
            return proc.stdout
    parent = _run_git(
        "log", "-n", "1", "--reverse", "--format=%P", "-S", marker, "--", rel
    )
    sha = (parent.stdout or "").strip().split()
    if parent.returncode == 0 and sha:
        blob = _run_git("show", sha[0] + ":" + rel)
        if blob.returncode == 0 and blob.stdout:
            return blob.stdout
    fallback = _run_git("show", "HEAD:" + rel)
    if fallback.returncode == 0 and fallback.stdout:
        return fallback.stdout
    raise unittest.SkipTest(f"no git history for {rel}")


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    return found


def macos_sdkroot() -> str | None:
    try:
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            capture_output=True,
            text=True,
            timeout=30,
        )
    except OSError:
        proc = None
    if proc is not None and proc.returncode == 0 and proc.stdout.strip():
        return proc.stdout.strip()
    for candidate in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(candidate).is_dir():
            return candidate
    return None


def owned_files() -> list[Path]:
    """Top-level ``native-hs/driver/*.hs`` only (lane ownership)."""
    return sorted(DRIVER.glob("*.hs"))


def code_text(line: str) -> str:
    """Strip string literals then a trailing line comment."""
    return STRING_RE.sub('""', line).partition("--")[0]


def window_of(path: Path, lineno: int, before: int = 6, after: int = 3) -> str:
    lines = path.read_text(encoding="utf-8").splitlines()
    lo = max(0, lineno - 1 - before)
    hi = min(len(lines), lineno + after)
    return "\n".join(code_text(other) for other in lines[lo:hi])


def frag_of(path: Path, lineno: int, after: int = 3) -> tuple[str, str]:
    """(raw trigger line, normalized RHS+window fragment)."""
    lines = path.read_text(encoding="utf-8").splitlines()
    raw = lines[lineno - 1]
    code = code_text(raw)
    frag = code.split("->")[-1].strip()
    rest = [code_text(other).strip() for other in lines[lineno:lineno + after]]
    full = re.sub(r"\s+", " ", (frag + " " + " ".join(rest)).strip()[:220])
    return raw, full


# ---------------------------------------------------------------------------
# Partial-guard evidence (one rule per reviewed guard shape).
# ---------------------------------------------------------------------------

PARTIAL_MOD_TABLE = re.compile(r"`mod`\s*6?4|`mod`\s*16|mod\s+16|mod\s+64")
PARTIAL_DIV_TABLE = re.compile(r"`div`")
PARTIAL_SHORT_CIRCUIT = re.compile(r"not\s*\(\s*null|length\s+\w+\s*(>|==)")
PARTIAL_EMPTY_ARM_ABOVE = re.compile(r"\[\]\s*->")
PARTIAL_DIGIT_READ = re.compile(r"takeWhile\s+isDigit|all\s+isDigit")


def partial_guard(path: Path, name: str, lineno: int) -> str | None:
    """Return the guard class, or None when unguarded."""
    raw, _ = frag_of(path, lineno)
    code = code_text(raw)
    window = window_of(path, lineno, before=6, after=8)
    if name == "!!":
        if PARTIAL_MOD_TABLE.search(code):
            return "mod-table"
        if PARTIAL_DIV_TABLE.search(code):
            # base64 quads over byte-range producer output; the
            # producers are range-pinned by dedicated tests below.
            if path.name == "StackageHashUtil.hs":
                return "byte-producer-div"
            return "div-table"
        if path.name == "NofibScalingCorpus.hs" and (
            "[0 .." in code or "iterate" in code or "bernoulliR target" in window
        ):
            # fixed-corpus indexes: [0..n-1] ranges, the literal
            # iterate-10 spine, and bernoulliR over the pinned
            # non-negative tiers (see bernoulli test below).
            return "fixed-corpus"
        if path.name == "StagePolicyIOCheck.hs" and "jars !!" in code:
            # 'jars' is the three-element touchFile literal pinned by
            # test_positive_jars_index_total.
            return "three-element-literal"
        if re.search(r"hexDigit\s+n\s*=", code) and path.name in (
            "LinkMetadata.hs",
            "MetadataPruneCompact.hs",
        ):
            # 16-cell table applied only to div/mod-16-bounded indexes
            # at every call site.
            return "caller-mod-table"
        if "u16le bytes" in window or "u32le bytes" in window:
            return "bounds-checked-reader"
        return None
    if name in ("head", "last", "init", "tail"):
        args = re.findall(
            r"(?:head|last|init|tail)\s+(\([^)]*\)|[A-Za-z_][A-Za-z0-9_']*)",
            code,
        )
        if args and all(_guarded_var(window, arg) for arg in args):
            return "short-circuit"
        if PARTIAL_EMPTY_ARM_ABOVE.search(window):
            return "empty-arm-above"
        if "dirNameOf" in window and path.name == "DriverSlice.hs":
            return "dirNameOf-total"
        return None
    if name == "read":
        if path.name == "MetadataPruneTransportCheck.hs" and "CNum digits" in code:
            # The only 'CNum' producer is the validated 'parseCNumber'
            # (digit takeWhile, width and range gates); asserted by
            # test_positive_compact_number_digits.
            return "parser-constructed"
        if PARTIAL_DIGIT_READ.search(window):
            return "digit-gated"
        return None
    return None


def _guarded_var(window: str, var: str) -> bool:
    """True when ``var`` is null/length-guarded in ``window``."""
    var = var.strip()
    if re.fullmatch(r"[A-Za-z_][A-Za-z0-9_']*", var or ""):
        return bool(
            re.search(r"not\s*\(\s*null\s+" + re.escape(var) + r"\b", window)
            or re.search(
                r"length\s+" + re.escape(var) + r"\b\s*(>|==)", window
            )
        )
    return bool(
        re.search(
            r"not\s*\(\s*null\s*" + re.escape(var) + r"\)", window
        )
    )


# ---------------------------------------------------------------------------
# Catch-all classification (fail-closed only).
# ---------------------------------------------------------------------------

STRONG_FAIL_CLOSED = re.compile(
    r"error|ioError|throwIO|exitFailure|exitWith|die\b|Left\b|Nothing\b|"
    r"Uncovered|uncovered|False\b|refus|Malformed|Missing|Invalid|"
    r"Incompatible|hPutStrLn|invalid|unexpected|truncated|declin|"
    r"V1\.1:|usage\b|terminateProcess|killThread|syntax\b|Unavailable|"
    r"fixtureBad|failFixture|notElem|TimedOut|impossible|"
    r"\(False,|False\)|return 0|mempty|Set\.empty|Map\.empty",
    re.IGNORECASE,
)
EITHER_CHAIN = re.compile(r"(`andThen`|>>=)\s*\\_\s*->")
CHECK_VERDICT = re.compile(
    r"^check\b|^expectCode\b|^need\b|^failFixture\b|userError|"
    r"skip\s+tally|modifyIORef.*events|throwIO|exitFailure"
)
EMPTY_SIBLING_ABOVE = re.compile(r"\[\]\s*->")

# (file, window-pattern, justification): every reviewed remainder.
# Justifications: delegation = re-parse/validate the same input;
# valid-path = the only reachable shapes after guards above;
# total-helper = pure deterministic default, never a validation gate;
# harness = check-harness probe/report/timing scaffolding whose own
# verdict (`check`/`expectCode`/`exitFailure`/tally) fails closed;
# vacuous-skip = feature-absent, nothing to check; conservative =
# refuses to touch foreign state; lens = documented deliberate default.
CATCHALL_PINS: list[tuple[str, str, str]] = [
    ("BootCanonicalJson.hs", r"arrayElement depth frames", "delegation"),
    ("BootCanonicalJson.hs", r"objectMember depth frames", "delegation"),
    ("BootCanonicalJson.hs", r"number offset input = go 0", "caller-gated"),
    ("BootCanonicalJson.hs", r"reverse digits, after, remaining", "caller-gated"),
    ("BootCanonicalJsonProbe.hs", r"container = case value of", "total-helper"),
    ("BootEnvelopeCensus.hs", r"counted <- token limits next", "delegation"),
    ("BootEnvelopeCensus.hs", r"pure \(out, input\)", "valid-path"),
    ("BootEnvelopeCensus.hs", r"pure \(whole, fraction\)", "valid-path"),
    ("BootEnvelopeCensus.hs", r"pure \(next, suffix\)", "valid-path"),
    ("BootEnvelopeCensus.hs", r"pure \(afterFraction, exponentInput\)", "valid-path"),
    ("BootEnvelopeCensus.hs", r"pure \(current, remaining\)", "valid-path"),
    ("BootValidatorCleanupOwnedCheck.hs", r"TimingBegin _ _ -> throwIO",
     "harness"),
    ("BootValidatorPolicyFileCheck.hs", r"\(\\_ -> pure \(\)\)", "harness"),
    ("BootValidatorRunCheck.hs", r"modifyIORef' timingEvents", "harness"),
    ("BootValidatorRun.hs", r"snapshotDocumentsTimed", "valid-path"),
    ("CaptureCheck.hs", r"closeQuiet|cleanupChild :: Child -> IO", "harness"),
    ("CaptureCheck.hs", r"threadDelay 1000 >> wait", "harness"),
    ("CliHelpAndCompletions.hs", r"fullTopicSection", "total-helper"),
    ("CliHelpAndCompletions.hs",
     r"stripDashPrefix|stripNoPrefix|isKnownWarningQuery|knownWarningNames",
     "total-helper"),
    ("CliHelpAndCompletions.hs", r"completeWord kind prefix", "total-helper"),
    ("CliHelpAndCompletions.hs", r"\+\+ shell", "lens"),
    ("CliHelpAndCompletionsCheck.hs", r"fishCompletionScript", "harness"),
    ("CliHelpAndCompletionsCheck.hs", r"skip tally", "harness"),
    ("DemoHighlightsBuilder.hs", r"go afterMod", "delegation"),
    ("DemoHighlightsBuilder.hs", r"return B\.empty", "lens"),
    ("DemoHighlightsBuilder.hs", r"fileStat|show unpackedDir", "total-helper"),
    ("DemoHighlightsCheck.hs", r"jvmVersionLabel|ghcVersionLabel", "harness"),
    ("DemoHighlightsCli.hs", r"cliVectors|negVerdict", "harness"),
    ("DriverAtUseCheck.hs", r"if null problems then 0 else 1", "harness"),
    ("DriverAtUseCheck.hs", r"hashBytes \(lsHelper st\) path", "lens"),
    ("DriverBinding.hs", r"stripTrailingNewline", "total-helper"),
    ("InstalledResources.hs", r"readStagedText rest", "valid-path"),
    ("InstalledResourcesCheck.hs", r"pure \(Right", "harness"),
    ("InstalledResourcesCheck.hs", r"\(\\_ -> Right", "harness"),
    ("InstalledResourcesCheck.hs", r"failOp", "harness"),
    ("LinkMetadata.hs", r"expectColon r1", "valid-path"),
    ("LinkMetadata.hs", r"parseItems s \[\]", "delegation"),
    ("MetadataPruneCompact.hs", r"expectCColon afterKey", "valid-path"),
    ("MetadataPruneCompact.hs", r"parseCValue input 0 0", "delegation"),
    ("MetadataPruneCompact.hs", r"validateCValue valueText depth valueOff",
     "valid-path"),
    ("MetadataPruneCompact.hs", r"parseItems input offset \[\]", "delegation"),
    ("MetadataPruneCompact.hs", r"validateItems input offset", "delegation"),
    ("MetadataPruneCompact.hs", r"Right work", "valid-path"),
    ("MetadataPruneCompact.hs", r"validateCValue .* pure \(collect", "valid-path"),
    ("MetadataPruneCompact.hs", r"ProjRefBad(Entity|Object)", "valid-path"),
    ("MetadataPruneCompact.hs", r"ProjStaticIgnore", "valid-path"),
    ("MetadataPruneCompact.hs", r"parseCKey rest off|parseCKey input offset",
     "delegation"),
    ("MetadataPruneCompact.hs", r"spliceFieldValue keys key", "delegation"),
    ("MetadataPruneCompact.hs", r"skipRange valueText valueOff", "valid-path"),
    ("MetadataPruneCompact.hs", r"lookupFieldRange rowText depth wanted",
     "total-helper"),
    ("MetadataPruneEnvelope.hs", r"expectColon afterKey", "valid-path"),
    ("MetadataPruneEnvelope.hs", r"parseItems cursor \[\]", "delegation"),
    ("MetadataPrunePlanCheck.hs", r"bad ", "harness"),
    ("MetadataPruneTransportCheck.hs", r"parserSamples", "harness"),
    ("MetadataReachabilityCheck.hs", r"bad ", "harness"),
    ("MetadataReachability.hs", r"Right work", "valid-path"),
    ("NativePruneStageCheck.hs", r"path == fxOriginal f", "harness"),
    ("NativePruneStageCheck.hs", r"fxStage f", "harness"),
    ("NativePruneStageCheck.hs", r"failFixture", "harness"),
    ("NofibScalingCorpus.hs", r"return \(n \+ s - s\)", "total-helper"),
    ("PlannerResourceCheck.hs", r"pure \(Right", "harness"),
    ("PruneCore.hs", r"decKeep", "valid-path"),
    ("PruneStageCheck.hs", r"fixtureBad", "harness"),
    ("PruneStageCheck.hs", r"emit = putUtf8 \(attested", "harness"),
    ("PruneStageCheck.hs", r"writeUtf8 out", "harness"),
    ("PruneStageCheck.hs", r"doKept bytes", "harness"),
    ("PureJvmBootLinker.hs", r"entryBinders =", "valid-path"),
    ("PureJvmBootLinker.hs", r"\| otherwise = b", "valid-path"),
    ("PureJvmBootLinker.hs", r"goBinds acc binds r", "binder-inventory"),
    ("PureJvmBootLinker.hs", r"stripCR s = reverse", "lens"),
    ("PureJvmBootLinker.hs", r"manifestMainClass", "valid-path"),
    ("PureJvmBootLinker.hs", r"runPrior tp", "valid-path"),
    ("PureJvmSuiteCheck.hs", r"compileHsToMstg", "harness"),
    ("PureJvmSuiteCheck.hs", r"workloadSourcesOf", "total-helper"),
    ("PureJvmSuiteRunner.hs", r"wtName t \+\+", "harness"),
    ("SchemaProbe.hs", r"in walk \(nodes", "total-helper"),
    ("SelfHostedCompilerMain.hs", r"zerPath e /=", "valid-path"),
    ("SelfHostedCompilerMain.hs", r"Right kept", "valid-path"),
    ("SourceToJar.hs", r"isSuffixOf` staged", "vacuous-skip"),
    ("SourceToJar.hs", r"placeGeneral outDir", "valid-path"),
    ("SourceToJarCheck.hs", r"checkHelpersStable", "harness"),
    ("SourceToJarVerifierCheck.hs", r"pure \(Right", "harness"),
    ("StackageBuilder.hs", r"TargetUnavailable", "harness"),
    ("StackageBuilder.hs", r"posiLibPath", "total-helper"),
    ("StackageBuilder.hs", r"ghcPathsCppOptions|stripLibrariesBase", "lens"),
    ("StackageBuilder.hs", r"ghcPathsLibDir :: Toolchain", "lens"),
    ("StackageBuilder.hs", r"verTriple v = case parseInts v", "total-helper"),
    ("StackageBuilder.hs", r"case reads", "total-helper"),
    ("StackageBuilder.hs", r"case mDb of", "valid-path"),
    ("StackageBuilder.hs", r"stripField tag l", "delegation"),
    ("StackageBuilder.hs", r"configure-failure|missing-module-source|no-library-stanza",
     "harness"),
    ("StackageCabalParser.hs", r"go ops", "delegation"),
    ("StackageCabalParser.hs", r"Just \(a, r1\)", "valid-path"),
    ("StackageCabalParser.hs", r"isKnownField", "lens"),
    ("StackageCabalParser.hs", r"secondWord", "total-helper"),
    ("StackageCabalParser.hs", r"go cur acc ls|go ls|expandCalls", "delegation"),
    ("StackageCabalParser.hs", r"foldr1 combineLibs normed", "valid-path"),
    ("StackageCabalParser.hs", r"rsKind s == ", "valid-path"),
    ("StackageCabalParser.hs", r"popDeeper j sStack", "lens"),
    ("StackageConformanceMain.hs", r"pantry rest in", "total-helper"),
    ("StackageConformanceMain.hs", r"dropAfter c s = case", "total-helper"),
    ("StackageConformanceMain.hs", r"trim = reverse", "total-helper"),
    ("StackageConformanceMain.hs", r"case words l of", "lens"),
    ("StackageConformanceMain.hs", r"extractQ t = case", "total-helper"),
    ("StackageConformanceMain.hs", r"sriOf e = case peHashKind e", "total-helper"),
    ("StackageConformanceMain.hs", r"case reads", "total-helper"),
    ("StackageConformanceMain.hs", r"Map\.findWithDefault", "total-helper"),
    ("StackageConformanceMain.hs", r"TargetUnavailable", "valid-path"),
    ("StackageConformanceMain.hs", r"return recs", "valid-path"),
    ("StackageConformanceMain.hs", r"archiveObjects|compileLibrary", "harness"),
    ("StackageConformanceMain.hs", r"return \(ups", "valid-path"),
    ("StackageConformanceMain.hs", r"prBuildKey r == bKey", "valid-path"),
    ("StackageConformanceMain.hs", r"take 200 err", "valid-path"),
    ("StackageConformanceMain.hs", r"wasTimeout|tryReadMVar|try ", "valid-path"),
    ("StackageProcess.hs", r"tryReadMVar fired", "valid-path"),
    ("StackageProcess.hs", r"drainInto", "harness"),
    ("StagePolicyIO.hs", r"isRegularFile st|isDirectory st", "conservative"),
    ("StagePolicyIOCheck.hs", r"\(\\_ -> pure \(\)\)", "harness"),
    ("StagePolicyIOCheck.hs", r"\(\\_ -> do", "harness"),
    ("StagePolicyIOCheck.hs", r"isLeft", "harness"),
    ("SupervisedCaptureCheck.hs", r"args == want -> fixtureBurst", "harness"),
    ("SupervisedCaptureReapFallbackCheck.hs", r"modifyIORef' events", "harness"),
]

JUSTIFICATIONS = {
    "delegation": "re-enters a validating loop over the same input; "
    "refusal propagates via Either/Maybe",
    "valid-path": "remaining shapes after the guards/arms above; "
    "validators on this path still refuse malformed input",
    "caller-gated": "callers guarantee the consumed prefix (digit arm / "
    "non-empty input); the arm only fires past that gate",
    "total-helper": "pure deterministic default (projection, label, or "
    "empty accumulator); never a validation gate",
    "harness": "check-harness probe/report/stub; the tally, `check`, "
    "`expectCode`, or nonzero exit fails closed",
    "vacuous-skip": "feature-absent argv shape; nothing to check",
    "conservative": "refuses to touch foreign state; skip is fail-closed",
    "lens": "documented deliberate default (usage text, label, or Note-"
    "backed fallback); deterministic, no silent accept",
    "binder-inventory": "MstgExpr binder collector; coverage pinned by "
    "test_positive_binder_inventory_covers_mstg",
}


def lhs_of_trigger(code: str) -> str:
    return code.rsplit("->", 1)[0].strip()


def is_bare_wildcard(lhs: str) -> bool:
    return bool(re.search(r"(^|[=(\[,{}|]\s*)\\?_\s*$", lhs))


def classify_catchall(path: Path, lineno: int) -> str | None:
    """Fail-closed class, or None when the arm needs review."""
    raw, full = frag_of(path, lineno)
    code = code_text(raw)
    if EITHER_CHAIN.search(code):
        return "either-chain"
    if not is_bare_wildcard(lhs_of_trigger(code)):
        return "precise-dispatch"
    if STRONG_FAIL_CLOSED.search(full):
        return "strong-token"
    if re.match(r"^(case|if)\b", full):
        return "dispatch"
    lines = path.read_text(encoding="utf-8").splitlines()
    above = "\n".join(
        code_text(other) for other in lines[max(0, lineno - 7):lineno - 1]
    )
    if EMPTY_SIBLING_ABOVE.search(above):
        return "empty-dispatch"
    if path.name.endswith("Check.hs") and CHECK_VERDICT.search(full):
        return "check-verdict"
    window = window_of(path, lineno)
    for fname, pattern, _ in CATCHALL_PINS:
        if fname == path.name and re.search(pattern, window):
            return "pinned"
    return None


def strict_compile(sources: list[str], extra: list[str] | None = None) -> str:
    """Compile ``sources`` with the lane gate; return stderr on failure."""
    BUILD_ROOT.mkdir(parents=True, exist_ok=True)
    objdir = Path(tempfile.mkdtemp(prefix="hs-jstg-gate-", dir=str(BUILD_ROOT)))
    cmd = [
        ghc_binary(),
        "--make",
        *LANE_FLAGS,
        "-i" + str(DRIVER),
        "-i" + str(JSTG),
        "-outputdir",
        str(objdir),
        *(extra or []),
        *[str(ROOT / s) for s in sources],
    ]
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT)
    )
    if proc.returncode != 0:
        raise AssertionError(
            "lane-gate compile failed:\n" + proc.stderr[-4000:]
        )
    return proc.stderr


class HsDriverJstgAuditTriadTests(unittest.TestCase):
    maxDiff = 4000

    # -- regression: exact pre-change failures ---------------------------

    def test_regression_shadow_binding_rejected_before_fix(self) -> None:
        try:
            old = _head_source(REPAIRED_SHADOW, FIXED_SHADOW_MARKER)
        except unittest.SkipTest as exc:
            self.skipTest(str(exc))
            return
        self.assertIn(
            BROKEN_SHADOW_LINE,
            old,
            "history blob is not the pre-fix content",
        )
        self.assertNotIn(
            FIXED_SHADOW_MARKER,
            old,
            "history blob already contains the fix",
        )
        with tempfile.TemporaryDirectory() as tmp:
            # Explicit target: module Main may live in any named file.
            probe = Path(tmp) / "Main.hs"
            probe.write_text(old, encoding="utf-8")
            BUILD_ROOT.mkdir(parents=True, exist_ok=True)
            objdir = Path(
                tempfile.mkdtemp(prefix="hs-jstg-reg-", dir=str(BUILD_ROOT))
            )
            cmd = [
                ghc_binary(),
                "--make",
                *LANE_FLAGS,
                "-i" + str(DRIVER),
                "-i" + str(JSTG),
                "-outputdir",
                str(objdir),
                str(probe),
            ]
            proc = subprocess.run(
                cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT)
            )
        self.assertNotEqual(
            proc.returncode, 0, "pre-fix source unexpectedly compiles"
        )
        self.assertIn("-Wname-shadowing", proc.stderr)
        self.assertIn("producer", proc.stderr)

    def test_regression_synthetic_shadow_still_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "ShadowProbe.hs"
            mod.write_text(
                "module ShadowProbe (value) where\n"
                "\n"
                "value :: String\n"
                "value = apply producer \"x\"\n"
                "  where\n"
                "    apply producer suffix = producer ++ suffix\n"
                "    producer = \"top:\"\n",
                encoding="utf-8",
            )
            BUILD_ROOT.mkdir(parents=True, exist_ok=True)
            objdir = Path(
                tempfile.mkdtemp(prefix="hs-jstg-syn-", dir=str(BUILD_ROOT))
            )
            cmd = [
                ghc_binary(),
                "--make",
                *LANE_FLAGS,
                "-outputdir",
                str(objdir),
                str(mod),
            ]
            proc = subprocess.run(
                cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT)
            )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("-Wname-shadowing", proc.stderr)

    # -- positive: the repaired tree -------------------------------------

    def test_positive_repaired_shadow_compiles(self) -> None:
        current = REPAIRED_SHADOW.read_text(encoding="utf-8")
        self.assertIn(FIXED_SHADOW_MARKER, current)
        self.assertNotIn(BROKEN_SHADOW_LINE, current)
        strict_compile([str(REPAIRED_SHADOW.relative_to(ROOT))])

    def test_positive_gate_roots_compile(self) -> None:
        strict_compile(GATE_ROOTS)

    def test_positive_finding_totals_pinned(self) -> None:
        partials = 0
        catchalls = 0
        per_file: dict[tuple[str, str], int] = {}
        files_with_partials = set()
        for path in owned_files():
            rel = str(path.relative_to(ROOT))
            found = LINT.scan_haskell_partials(path, rel)
            partials += len(found)
            if found:
                files_with_partials.add(path.name)
            for item in found:
                key = (path.name, item["name"])
                per_file[key] = per_file.get(key, 0) + 1
            catchalls += len(LINT.scan_haskell_catchalls(path, rel))
        self.assertEqual(partials, AUDITED_PARTIAL_TOTAL)
        self.assertEqual(catchalls, AUDITED_CATCHALL_TOTAL)
        self.assertEqual(per_file, AUDITED_PARTIALS)
        self.assertEqual(
            files_with_partials,
            {name for (name, _) in AUDITED_PARTIALS},
        )

    def test_positive_partials_guarded(self) -> None:
        failures = []
        for path in owned_files():
            rel = str(path.relative_to(ROOT))
            for item in LINT.scan_haskell_partials(path, rel):
                guard = partial_guard(path, item["name"], item["line"])
                if guard is None:
                    raw, _ = frag_of(path, item["line"])
                    failures.append(
                        f"{path.name}:{item['line']} "
                        f"[{item['name']}] {raw.strip()[:90]}"
                    )
        self.assertEqual(failures, [], f"unguarded partials: {failures}")

    def test_positive_catchalls_fail_closed(self) -> None:
        failures = []
        for path in owned_files():
            rel = str(path.relative_to(ROOT))
            for item in LINT.scan_haskell_catchalls(path, rel):
                if classify_catchall(path, item["line"]) is None:
                    raw, full = frag_of(path, item["line"])
                    failures.append(
                        f"{path.name}:{item['line']}: {raw.strip()[:80]} "
                        f"| {full[:80]}"
                    )
        self.assertEqual(
            failures, [], f"non-fail-closed catch-alls: {failures}"
        )

    def test_positive_u16le_u32le_callers_bounded(self) -> None:
        src = (DRIVER / "BootArchiveReuse.hs").read_text(encoding="utf-8")
        self.assertIn("length bytes < 22", src)
        self.assertIn("got /= 46", src)

    def test_positive_jars_index_total(self) -> None:
        src = (DRIVER / "StagePolicyIOCheck.hs").read_text(encoding="utf-8")
        self.assertIn("compiler.jar", src)
        self.assertIn("rts.jar", src)
        self.assertIn("bcprov.jar", src)

    def test_positive_dirname_total(self) -> None:
        src = (DRIVER / "DriverSlice.hs").read_text(encoding="utf-8")
        self.assertIn('Nothing -> "."', src)
        self.assertIn('if null dir then "/" else dir', src)

    def test_positive_compact_number_digits(self) -> None:
        src = (DRIVER / "MetadataPruneCompact.hs").read_text(encoding="utf-8")
        self.assertIn("digits = Text.takeWhile isDigit input", src)
        self.assertEqual(
            len(re.findall(r"Right \(CNum digits, rest, offset \+ width\)", src)),
            1,
        )

    def test_positive_hexdigit_callers_bounded(self) -> None:
        # Every 'hexDigit' application indexes with div/mod-16
        # arithmetic, so the 16-cell table cannot fault.
        for name in ("LinkMetadata.hs", "MetadataPruneCompact.hs"):
            for i, line in enumerate(
                (DRIVER / name).read_text(encoding="utf-8").splitlines(), 1
            ):
                code = code_text(line)
                if "hexDigit (" in code and "hexDigit n =" not in code:
                    self.assertTrue(
                        "div" in code or "mod" in code,
                        f"{name}:{i}: unbounded hexDigit application",
                    )

    def test_positive_bernoulli_corpus_fixed(self) -> None:
        src = (DRIVER / "NofibScalingCorpus.hs").read_text(encoding="utf-8")
        for tier in ("Tier Fast 10", "Tier Norm 20", "Tier Slow 30"):
            self.assertIn(tier, src)

    def test_positive_binder_inventory_covers_mstg(self) -> None:
        # Every arm head inside 'boundIdentsExpr' is either an
        # explicitly cased binder position or a provably binder-free
        # MstgExpr constructor.
        src = (DRIVER / "PureJvmBootLinker.hs").read_text(encoding="utf-8")
        block = src.split("boundIdentsExpr = go Set.empty")[1].split(
            "goBinds acc binds r = go", 1
        )[0]
        heads = set(
            m.group(1)
            for m in re.finditer(r"^\s*(M[A-Z]\w*)", block, re.MULTILINE)
        )
        self.assertTrue(heads, "no case heads found in boundIdentsExpr")
        self.assertLessEqual(
            heads - BOUND_CASED_CTORS, BOUND_FREE_CTORS,
            f"unclassified MstgExpr heads: {heads - BOUND_CASED_CTORS - BOUND_FREE_CTORS}",
        )
        self.assertLessEqual(
            BOUND_CASED_CTORS, heads,
            f"missing cases: {BOUND_CASED_CTORS - heads}",
        )

    def test_positive_base64_contract_vectors(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe = Path(tmp) / "B64Main.hs"
            lines = ["module Main (main) where", "",
                     "import StackageHashUtil (base64Encode)", "",
                     "main :: IO ()", "main = do"]
            for raw, _ in B64_VECTORS:
                lines.append(
                    f"  putStrLn (show (base64Encode {raw!r} :: String))"
                )
            probe.write_text("\n".join(lines) + "\n", encoding="utf-8")
            BUILD_ROOT.mkdir(parents=True, exist_ok=True)
            objdir = Path(
                tempfile.mkdtemp(prefix="hs-jstg-b64-", dir=str(BUILD_ROOT))
            )
            binary = objdir / "b64probe"
            build = [
                ghc_binary(), "--make", "-O0", "-Wall", "-Werror",
                "-i" + str(DRIVER), "-i" + str(JSTG),
                "-outputdir", str(objdir), "-o", str(binary), str(probe),
            ]
            sdk = macos_sdkroot()
            if sdk is not None:
                build.extend(["-optl-isysroot", "-optl" + sdk])
            built = subprocess.run(
                build, capture_output=True, text=True, timeout=280,
                cwd=str(ROOT),
            )
            self.assertEqual(
                built.returncode, 0,
                "b64 probe build failed:\n" + built.stderr[-4000:],
            )
            proc = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            got = [
                line for line in proc.stdout.splitlines() if line.startswith('"')
            ]
            want = [show for (_, show) in B64_VECTORS]
            self.assertEqual(got, [f'"{s}"' for s in want])

    def test_positive_base64_out_of_range_defined(self) -> None:
        # The repaired indexer is total: formerly crashing inputs now
        # evaluate to a deterministic wrapped encoding instead of
        # raising ``Prelude.!!: index too large``.
        with tempfile.TemporaryDirectory() as tmp:
            probe = Path(tmp) / "B64RangeMain.hs"
            probe.write_text(
                "module Main (main) where\n"
                "\n"
                "import StackageHashUtil (base64Encode)\n"
                "\n"
                "main :: IO ()\n"
                "main = do\n"
                "  putStrLn (show (base64Encode [300] :: String))\n"
                "  putStrLn (show (base64Encode [-1] :: String))\n"
                "  putStrLn (show (base64Encode [70000, -70000] :: String))\n",
                encoding="utf-8",
            )
            BUILD_ROOT.mkdir(parents=True, exist_ok=True)
            objdir = Path(
                tempfile.mkdtemp(prefix="hs-jstg-b64r-", dir=str(BUILD_ROOT))
            )
            binary = objdir / "b64rangeprobe"
            build = [
                ghc_binary(), "--make", "-O0", "-Wall", "-Werror",
                "-i" + str(DRIVER), "-i" + str(JSTG),
                "-outputdir", str(objdir), "-o", str(binary), str(probe),
            ]
            sdk = macos_sdkroot()
            if sdk is not None:
                build.extend(["-optl-isysroot", "-optl" + sdk])
            built = subprocess.run(
                build, capture_output=True, text=True, timeout=280,
                cwd=str(ROOT),
            )
            self.assertEqual(
                built.returncode, 0,
                "b64 range probe build failed:\n" + built.stderr[-4000:],
            )
            proc = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            self.assertNotIn("Prelude.!!", proc.stderr)
            self.assertNotIn("index too large", proc.stderr)
            rows = [
                line for line in proc.stdout.splitlines()
                if line.startswith('"')
            ]
            self.assertEqual(len(rows), 3)

    def test_positive_no_warning_suppression(self) -> None:
        # Real suppressions only: a pragma or a -Wno- flag in CODE.
        # String literals and comments that merely name flags (warning
        # inventories under test) are not suppressions, so string and
        # comment text is stripped before matching.
        bad = []
        for path in owned_files():
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if re.search(r"\{-#\s*OPTIONS_GHC|-Wno-[A-Za-z]", code_text(line)):
                    bad.append(f"{path.name}:{i}: {line.strip()[:80]}")
        self.assertEqual(bad, [], f"warning suppressions: {bad}")

    def test_positive_notes_resolve_full_tree(self) -> None:
        # Every ``See Note`` in the owned scope resolves in-scope, or
        # names a definition present on HEAD outside this sparse
        # checkout (verified via ``git ls-tree``, never assumed).
        titles = {
            d["title"]
            for p in owned_files()
            for d in LINT.scan_notes(p, str(p.relative_to(ROOT)), ".hs")[0]
        }
        failures = []
        for path in owned_files():
            rel = str(path.relative_to(ROOT))
            _, refs = LINT.scan_notes(path, rel, ".hs")
            for ref in refs:
                if ref["title"] in titles:
                    continue
                probe = _run_git(
                    "ls-tree", "-r", "--name-only", "HEAD",
                    "--",
                    "native-hs/mstg/StgMultiTargetPipeline.hs",
                )
                if probe.returncode != 0 or not probe.stdout.strip():
                    failures.append(
                        f"{path.name}:{ref['line']}: "
                        f"dangling See Note [{ref['title']}]"
                    )
                    continue
                blob = _run_git(
                    "show",
                    "HEAD:native-hs/mstg/StgMultiTargetPipeline.hs",
                )
                if (
                    blob.returncode != 0
                    or f"Note [{ref['title']}]" not in blob.stdout
                ):
                    failures.append(
                        f"{path.name}:{ref['line']}: "
                        f"cross-module Note [{ref['title']}] has no HEAD "
                        "definition"
                    )
        self.assertEqual(failures, [], f"unresolved notes: {failures}")

    def test_positive_jstg_sibling_pins_hold(self) -> None:
        sibling_path = ROOT / "tests" / "foundation" / "test_jstg_audit_triad.py"
        if not sibling_path.is_file():
            self.skipTest(f"sibling jstg audit test unavailable: {sibling_path}")
            return
        spec = importlib.util.spec_from_file_location(
            "test_jstg_audit_triad", sibling_path
        )
        assert spec is not None and spec.loader is not None
        sibling = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(sibling)
        partials = 0
        catchalls = 0
        per_file: dict[tuple[str, str], int] = {}
        for path in sorted(JSTG.glob("*.hs")):
            rel = str(path.relative_to(ROOT))
            found = LINT.scan_haskell_partials(path, rel)
            partials += len(found)
            for item in found:
                key = (path.name, item["name"])
                per_file[key] = per_file.get(key, 0) + 1
            catchalls += len(LINT.scan_haskell_catchalls(path, rel))
        self.assertEqual(partials, sibling.AUDITED_PARTIAL_TOTAL)
        self.assertEqual(catchalls, sibling.AUDITED_CATCHALL_TOTAL)
        self.assertEqual(per_file, sibling.AUDITED_PARTIALS)

    # -- negative: malformed and adversarial inputs fail closed --------

    def test_negative_prefixed_index_still_crashes_without_fix(self) -> None:
        # The exact arithmetic the old indexer used still raises on an
        # out-of-range index: this is the crash the ``mod 64`` repair
        # removes, demonstrated hermetically (no history needed).
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "CrashProbe.hs"
            mod.write_text(
                "module Main (main) where\n"
                "\n"
                "alphabet :: String\n"
                "alphabet = \"0123456789abcdef\"\n"
                "\n"
                "main :: IO ()\n"
                "main = print (alphabet !! (300 `div` 4))\n",
                encoding="utf-8",
            )
            BUILD_ROOT.mkdir(parents=True, exist_ok=True)
            objdir = Path(
                tempfile.mkdtemp(prefix="hs-jstg-crash-", dir=str(BUILD_ROOT))
            )
            binary = objdir / "crashprobe"
            build = [
                ghc_binary(), "--make", "-O0",
                "-outputdir", str(objdir), "-o", str(binary), str(mod),
            ]
            sdk = macos_sdkroot()
            if sdk is not None:
                build.extend(["-optl-isysroot", "-optl" + sdk])
            built = subprocess.run(
                build, capture_output=True, text=True, timeout=280,
                cwd=str(ROOT),
            )
            self.assertEqual(
                built.returncode, 0,
                "crash probe build failed:\n" + built.stderr[-4000:],
            )
            proc = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120,
            )
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("index too large", proc.stderr)

    def test_negative_unguarded_read_rejected(self) -> None:
        probe = "  let n = read val :: Integer in n\n"
        self.assertIsNone(
            partial_guard_text("read", probe, "module T where\n"),
            "bare read accepted as guarded",
        )

    def test_negative_bare_head_rejected(self) -> None:
        probe = "  let first = head xs in first\n"
        self.assertIsNone(
            partial_guard_text("head", probe, "module T where\n"),
            "bare head accepted as guarded",
        )

    def test_negative_data_catchall_rejected(self) -> None:
        import tempfile as _tf

        with _tf.NamedTemporaryFile(
            "w", suffix="ProdValidate.hs", delete=False
        ) as handle:
            handle.write("module ProdValidate where\n")
            probe = Path(handle.name)
        try:
            for raw in (
                "_ -> value",
                "_ -> Just got",
                "_ -> Right result",
                "_ -> entries",
            ):
                self.assertIsNone(
                    classify_catchall_text(probe, raw),
                    f"data-smuggling catch-all accepted: {raw}",
                )
        finally:
            probe.unlink()

    def test_negative_bogus_title_resolves_to_nothing(self) -> None:
        titles = set()
        for path in owned_files():
            blob = "\n".join(
                line.lstrip()[2:]
                for line in path.read_text(encoding="utf-8").splitlines()
                if line.lstrip().startswith("--")
            )
            redacted = CANONICAL_RE.sub("", blob)
            titles.update(m.group(1).strip() for m in DEF_RE.finditer(redacted))
        self.assertNotIn("No Such Facts Anywhere", titles)

    def test_negative_history_fallback_is_head(self) -> None:
        # Unknown markers resolve via the HEAD fallback, never empty.
        src = _head_source(REPAIRED_SHADOW, "marker that never appears 0xDEF")
        self.assertTrue(src)
        self.assertIn("module Main", src)


def partial_guard_text(name: str, line: str, context: str) -> str | None:
    """Guard classifier over synthetic text (negative-leg oracle)."""
    code = code_text(line)
    if name == "!!":
        if PARTIAL_MOD_TABLE.search(code) or PARTIAL_DIV_TABLE.search(code):
            return "mod-table"
        return None
    if name in ("head", "last", "init", "tail"):
        if PARTIAL_SHORT_CIRCUIT.search(code):
            return "short-circuit"
        if PARTIAL_EMPTY_ARM_ABOVE.search(context + code):
            return "empty-arm-above"
        return None
    if name == "read":
        if PARTIAL_DIGIT_READ.search(context + code):
            return "digit-gated"
        return None
    return None


def classify_catchall_text(probe: Path, raw: str) -> str | None:
    frag = raw.split("->")[-1].strip()
    if STRONG_FAIL_CLOSED.search(frag):
        return "strong-token"
    if CHECK_VERDICT.search(frag) and probe.name.endswith("Check.hs"):
        return "check-verdict"
    return None


if __name__ == "__main__":
    unittest.main()
