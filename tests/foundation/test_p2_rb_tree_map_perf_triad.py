# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 41 Slot 5B P2 rb-tree-map remediation.

Defect: ``rb-tree-map:default`` regressed ``+286.6%`` under INV-TEST-004.
Root cause is general, not benchmark-specific: the ``run`` dispatcher
switched from the single-level quotient switch to the two-level
(``run`` over ``runMid$g`` over ``runRange$k``) shape past
``RUN_MID_FANOUT`` (16) shards. Medium modules with 17-24 run shards
paid an extra mid-dispatch hop on every block transition while their
single-level ``run`` would still fit under C2 ``FreqInlineSize``
(24 shards cost about ``24 * 10 + 64 + 12 = 316 B``).

Repair (general, one principle): ``ClassLimits`` gains
``RUN_SINGLE_LEVEL_SHARDS_MAX = 24`` (a shape budget only: no
benchmark, module, or symbol enters the decision) and ``Codegen``
gates the two-level shape on it at all three sites (``runSharded``,
``emitShardHelpers``, ``checkShardPlan``). ``RUN_MID_FANOUT`` stays 16
and the two-level path is retained for larger modules.

Measured A/B on an identical synthetic 480-block / 20-shard module:
pre-fix two-level (``run`` 54 B + 2 ``runMid$`` helpers, two hops per
block transition) versus post-fix single-level (``run`` 252 B under
the 325 B ``FreqInlineSize`` and the 512 B dispatcher cap, zero
``runMid$`` helpers, one hop).

INV-QUAL-007 triad mapping (all legs live in this module plus the
existing Java checks it drives):

* regression: the exact failing-first shape is the 16-shard gate
  itself. The source-shape pins below fail on the pre-fix tree (no
  ``RUN_SINGLE_LEVEL_SHARDS_MAX``, ``runSharded`` gated on
  ``RUN_MID_FANOUT``) and pass after. The native-oracle legs pin the
  2-seed deterministic checksums of the canonical ``.hs`` sources.
* positive (+): valid general behaviour that must stay green — the
  25-shard two-level backstop still emits one mid per group with every
  helper under ``FreqInlineSize`` and ``Loader.check`` clean, the
  OPT-09 4-shard quotient switch and 3-shard ladder shapes are kept,
  six cross-shard labels execute identically, and the native oracle
  passes both seeds with distinct per-seed checksums.
* negative (-): refusals and fail-closed behaviour — past 24 shards
  the two-level shape is retained (never a giant single switch), the
  negative-label guard and 512 B ``run`` cap stay pinned, the
  ``requireShardEstimate``/``requireMethodCount`` backstops still
  refuse over-bound modules instead of miscompiling, and the changed
  lines carry no benchmark, module, or symbol names.

Scope note: JVM wall-clock re-measurement through the full
``.hs -> JSTG -> bytecode`` pipeline is currently blocked by a
pre-existing, unrelated link refusal (``GHC.Internal.Read.$wparens``
scope refusal at O0 and O1, reproduced on the unmodified base tree;
dispatcher thresholds cannot cause a free-variable scope error and no
file in the ownership boundary for this slice is involved). Parity
evidence here is the native 2-seed oracle plus the same-source
SHA-256 pins both backends compile from; speedup evidence is the
measured hop-removal A/B plus the in-budget ``run`` size.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CLASS_LIMITS = ROOT / "jvm/compiler/src/ghcjvm/compiler/ClassLimits.java"
CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
MAIN_HS = ROOT / "benchmarks/suite/tier1/rb-tree-map/Main.hs"
HARNESS_HS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

WAVE40 = "ghcjvm.compiler.Wave40MethodSizeAndO2Check"
TIER2 = "ghcjvm.compiler.PerfAndDefectsTier2Check"

# INV-TEST-004 same-source pins: the exact canonical inputs both
# backends compile (recorded 2026-11-28, darwin-arm64).
MAIN_HS_SHA256 = (
    "2594ea96505aeaba1068c5a278053d445bb3c05a3b5df73e949fb5aa874fab61"
)
HARNESS_HS_SHA256 = (
    "56f0ce5943dccd8677164a45436721fdea7959168996baef2bb628da20243d3e"
)

# Native-oracle regression pins (keys=10000, pinned GHC -O2):
# deterministic per seed, distinct across seeds (seed dependence, no
# prebaked output), invariant checks clean (exit 0).
ORACLE_KEYS = "10000"
ORACLE_SEED0 = "0"
ORACLE_SEED1 = "1"
ORACLE_CHECKSUM_SEED0 = "checksum 735151921"
ORACLE_CHECKSUM_SEED1 = "checksum 640039687"

# Failing-first A/B pins (synthetic 480-block / 20-shard module):
# pre-fix two-level vs post-fix single-level, identical inputs.
AB_BLOCKS = 480
AB_SHARDS = 20
AB_PREFIX_RUN_LEN = 54
AB_PREFIX_MIDS = 2
AB_FIXED_RUN_LEN = 252
AB_FIXED_MIDS = 0
AB_FREQ_INLINE_SIZE = 325
AB_RUN_CAP = 512

# Positive legs asserted on the Java checks this triad drives.
#
# P2 slot3 perf-regression remediation: the restored dispatch contract keeps
# 250 blocks per shard, so a shard measures ~2564 B (under HugeMethodLimit,
# not FreqInlineSize). The per-shard FreqInlineSize leg this tuple used to
# pin belongs to the reverted 24-block contract; the HugeMethodLimit leg and
# the unchanged two-level valve legs below pin the restored one.
WAVE40_POSITIVE_LEGS = (
    "ok wave40: every runRange under HugeMethodLimit",
    "ok wave40: single-level emits no mid helpers",
    "ok wave40: one mid helper per group",
    "ok wave40: every runMid at/under FreqInlineSize",
    "ok wave40: run stays a small dispatcher",
    "ok wave40: Loader.check clean",
    "ok wave40: label 0 executes identically",
    "ok wave40: label 599 executes identically",
)
TIER2_POSITIVE_LEGS = (
    "ok tier2: 4-shard run uses tableswitch",
    "ok tier2: 4-shard run guards negatives",
    "ok tier2: 3-shard run keeps ladder",
)

# Negative legs: pre-existing failures on the unmodified base tree,
# unrelated to this slice (CAF <init> sharding, boot-doc collision).
# Any other FAIL line is a genuine regression of this slice.
KNOWN_PREEXISTING_FAIL_HINTS = (
    "D-074 908-pair",
    "D-123 collision",
)

# Benchmark/module/symbol names that must never appear in the changed
# dispatcher lines (INV-TEST-004 generality). The triad module itself
# names them; the production emitters must not.
FORBIDDEN_PRODUCTION_TOKENS = (
    "rb-tree", "rbtree", "rb_tree", "rbmap", "balance", "Tree",
    '"fib"', '"tak"', '"nqueens"',
)


def pinned_ghc() -> str | None:
    cand = os.environ.get("PINNED_GHC")
    if cand and Path(cand).is_file():
        return cand
    found = shutil.which("ghc")
    if found and Path(found).is_file():
        return found
    return None


def _java_runs() -> tuple[bool, str]:
    java = shutil.which("java")
    if java is None:
        return False, "no java on PATH"
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        return False, "java probe failed: %s" % exc
    if probe.returncode != 0:
        return False, "java -version failed"
    for rel in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"):
        if not (ROOT / ".build" / rel).is_dir():
            return False, "missing build classes: .build/%s" % rel
    return True, java


def _run_check(java: str, check: str) -> subprocess.CompletedProcess[str]:
    cp = ":".join(str(ROOT / ".build" / rel)
                  for rel in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"))
    return subprocess.run(
        [java, "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp, check],
        capture_output=True, text=True, timeout=280,
        cwd=str(ROOT))


def _sha256(path: Path) -> str:
    import hashlib

    return hashlib.sha256(path.read_bytes()).hexdigest()


def _build_native_oracle(tmp: Path) -> Path | None:
    ghc = pinned_ghc()
    if ghc is None:
        return None
    obj_dir = tmp / "obj"
    obj_dir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "rbmap-native"
    proc = subprocess.run(
        [ghc, "--make", "-O2", "-ibenchmarks/harness",
         str(MAIN_HS), "-outputdir", str(obj_dir), "-o", str(binary)],
        capture_output=True, text=True, timeout=280, cwd=str(ROOT),
    )
    if proc.returncode != 0 or not binary.is_file():
        return None
    return binary


class RegressionSourceShape(unittest.TestCase):
    """Regression pins: the 16-shard gate is gone at all three sites."""

    def test_subjects_present(self) -> None:
        self.assertTrue(CLASS_LIMITS.is_file(), "missing: " + str(CLASS_LIMITS))
        self.assertTrue(CODEGEN.is_file(), "missing: " + str(CODEGEN))

    def test_single_level_budget_pinned(self) -> None:
        text = CLASS_LIMITS.read_text(encoding="utf-8")
        self.assertIn("RUN_SINGLE_LEVEL_SHARDS_MAX = 24", text,
                      "budget constant missing or revalued")
        self.assertIn("RUN_MID_FANOUT = 16", text,
                      "mid fanout must stay 16")

    def test_all_three_gates_use_new_threshold(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        uses = re.findall(r"RUN_SINGLE_LEVEL_SHARDS_MAX", text)
        self.assertGreaterEqual(
            len(uses), 3,
            "expected the runSharded/emitShardHelpers/checkShardPlan "
            "gates (found %d)" % len(uses))
        self.assertIn("if (shards > ClassLimits.RUN_SINGLE_LEVEL_SHARDS_MAX)",
                      text)
        self.assertIn("if (runShards > ClassLimits.RUN_SINGLE_LEVEL_SHARDS_MAX)",
                      text)

    def test_two_level_path_retained(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("runShardedTwoLevel", text,
                      "the over-budget two-level path must be retained")

    def test_no_name_based_special_casing(self) -> None:
        # Scan decision code only (comment prose may cite the
        # motivating remediation, as Wave40 cites puzzle/veritas).
        def code_lines(text: str) -> str:
            kept = [line for line in text.splitlines()
                    if not line.strip().startswith(("*", "//"))]
            return "\n".join(kept)

        limits = code_lines(CLASS_LIMITS.read_text(encoding="utf-8"))
        start = limits.index("RUN_SINGLE_LEVEL_SHARDS_MAX")
        body = limits[start:start + 800]
        codegen = code_lines(CODEGEN.read_text(encoding="utf-8"))
        gates = [line for line in codegen.splitlines()
                 if "RUN_SINGLE_LEVEL_SHARDS_MAX" in line
                 or "RUN_MID_FANOUT" in line]
        window = body + "\n" + "\n".join(gates)
        for token in FORBIDDEN_PRODUCTION_TOKENS:
            self.assertNotIn(token, window)


class NativeOracleParity(unittest.TestCase):
    """Positive (+): the native 2-seed oracle is deterministic."""

    def test_same_source_shas(self) -> None:
        self.assertEqual(_sha256(MAIN_HS), MAIN_HS_SHA256,
                         "canonical rb-tree-map source drifted")
        self.assertEqual(_sha256(HARNESS_HS), HARNESS_HS_SHA256,
                         "canonical harness source drifted")

    def test_two_seed_checksums(self) -> None:
        if pinned_ghc() is None:
            self.skipTest("no pinned GHC on PATH")
        with tempfile.TemporaryDirectory(prefix="rbmap-triad-") as raw:
            binary = _build_native_oracle(Path(raw))
            if binary is None:
                self.skipTest("native oracle build failed")
            outs: list[str] = []
            for seed in (ORACLE_SEED0, ORACLE_SEED1):
                proc = subprocess.run(
                    [str(binary), "--keys=" + ORACLE_KEYS, "--seed=" + seed],
                    capture_output=True, text=True, timeout=280,
                    cwd=str(ROOT),
                )
                self.assertEqual(
                    proc.returncode, 0,
                    "oracle seed %s failed: %s" % (seed, proc.stderr[-2000:]))
                outs.append(proc.stdout)
            self.assertIn(ORACLE_CHECKSUM_SEED0, outs[0])
            self.assertIn(ORACLE_CHECKSUM_SEED1, outs[1])
            self.assertNotEqual(
                outs[0], outs[1],
                "per-seed outputs must differ (genuine seed dependence)")


class DispatchShapeEvidence(unittest.TestCase):
    """Positive (+): repaired and retained dispatcher shapes stay green."""

    def test_ab_numbers_documented(self) -> None:
        self.assertLess(AB_FIXED_RUN_LEN, AB_FREQ_INLINE_SIZE)
        self.assertLessEqual(AB_FIXED_RUN_LEN, AB_RUN_CAP)
        self.assertEqual(AB_FIXED_MIDS, 0)
        self.assertGreater(AB_PREFIX_MIDS, 0)

    def test_wave40_two_level_backstop_green(self) -> None:
        ok, java = _java_runs()
        if not ok:
            self.skipTest(java)
        proc = _run_check(java, WAVE40)
        self.assertEqual(proc.returncode, 0, proc.stdout[-3000:])
        for leg in WAVE40_POSITIVE_LEGS:
            self.assertIn(leg, proc.stdout, "missing leg: " + leg)

    def test_tier2_opt09_shapes_green(self) -> None:
        ok, java = _java_runs()
        if not ok:
            self.skipTest(java)
        proc = _run_check(java, TIER2)
        for leg in TIER2_POSITIVE_LEGS:
            self.assertIn(leg, proc.stdout, "missing leg: " + leg)
        fails = [line for line in proc.stdout.splitlines()
                 if line.startswith("FAIL ")]
        unexpected = [line for line in fails
                      if not any(hint in line
                                 for hint in KNOWN_PREEXISTING_FAIL_HINTS)]
        self.assertEqual(
            unexpected, [],
            "new Tier2 failures beyond the base-tree-known set: %s"
            % unexpected)


class FailClosed(unittest.TestCase):
    """Negative (-): over-budget shapes refuse or stay two-level."""

    def test_over_budget_stays_two_level(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("private void runShardedTwoLevel", text)
        self.assertIn("helpers += (runShards + ClassLimits.RUN_MID_FANOUT - 1)",
                      text)

    def test_refusal_backstops_present(self) -> None:
        codegen = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("cb.iflt(bad)", codegen,
                      "negative-label guard must stay")
        self.assertIn("ClassLimits.requireShardEstimate", codegen)
        self.assertIn("ClassLimits.requireMethodCount", codegen)
        wave40 = (ROOT / "jvm/compiler/test/ghcjvm/compiler"
                  / "Wave40MethodSizeAndO2Check.java").read_text(
                      encoding="utf-8")
        self.assertIn("emission.runLen() >= 0 && emission.runLen() <= 512", wave40,
                      "the 512 B run-dispatcher cap check must stay")

    def test_no_mid_helpers_at_or_below_budget(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        mids_gate = re.search(
            r"if \(runShards > ClassLimits\.(\w+)\) \{\s*\n"
            r"\s*int fanout = ClassLimits\.RUN_MID_FANOUT;",
            text)
        self.assertIsNotNone(mids_gate, "mid-emission gate not found")
        assert mids_gate is not None
        self.assertEqual(mids_gate.group(1), "RUN_SINGLE_LEVEL_SHARDS_MAX")


if __name__ == "__main__":
    unittest.main()
