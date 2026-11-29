# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 W39->W40 dispatch-shard perf regression.

Defect: between Wave 39 (``1f13cecec``) and Wave 40 (``41f279802``)
``integer-divmod:default`` regressed ``1.89x -> 12.38x`` warm
(``+554.0%``; JVM wall ``2.98ms -> 16.96ms`` while native stayed ``~1.37ms``)
and the NoFib geomean regressed ``7.10x -> 10.96x`` (``+55%``), with every
tier-1 cell and every NoFib category regressing warm and cold
(``PERF-DASHBOARD-AUDIT.md`` A5 legs vs ``2026-11-24-post-wave39-darwin4``).

Root cause is general, not benchmark-specific: WO-NOFIB-O2-C2-BAILOUT
(``6fb6b6bd7``) cut ``RUN_SHARD_BLOCKS`` 250 -> 24 so every ``runRange$k``
would sit under C2 ``FreqInlineSize`` and the dispatch would inline and
collapse. The collapse did not materialize. 10x more shard boundaries add
one ``run -> runRange$k`` round-trip (plus ``idiv`` and an extra switch) to
every block transition and 10x more methods to load, verify, and JIT-compile,
while hot loops that fit in one 250-block shard (``Main``: 11 shards at 24,
1 at 250; ``BenchmarkHarness``: 35 at 24, 4 at 250) now span many 24-block
shards. Ruled out by direct evidence: the tier2 workload and harness are
frozen (ruler skew excluded -- ``BenchmarkHarness.hs`` is untouched in the
window and tier2 never uses the NoFib inner timer); ``DemandThunkElisionPass``
emits byte-identical JSTG on the divmod program (zero matches/rewrites, so
it cannot be the 7x); ``BigNatOps`` division/quotRem code is untouched in the
window and the divmod call sites still hit the ``IntegerFastOps`` fast paths.

Repair (general, one principle): restore the last-known-good
``RUN_SHARD_BLOCKS = 250`` (Wave 39: divmod 1.89x, NoFib 7.10x) while
keeping the two-level ``runMid$g`` valve (``RUN_SINGLE_LEVEL_SHARDS_MAX``,
``RUN_MID_FANOUT``) for pathological modules past 6000 blocks. No benchmark,
module, or symbol enters the decision.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
checks it drives):

* regression: the reverted 24-block contract itself. The source-shape pins
  below fail on the pre-fix tree (``RUN_SHARD_BLOCKS == 24``,
  per-shard FreqInlineSize budget, 24-based shard-count tables) and pass
  after; the native-oracle legs pin the deterministic checksums of the
  canonical divmod sources (same seed -> same checksum, distinct across
  seeds, exit 0).
* positive (+): valid general behaviour that must stay green -- the reworked
  ``Wave40MethodSizeAndO2Check`` (single-level shape for realistic modules,
  two-level valve for pathological ones, Loader clean, boundary execution),
  the ``PerfCompilerTier1Check`` shard legs, the ``PerfAndDefectsTier2Check``
  OPT-09 shape legs, and the general ``NofibBignatLimbsCheck`` differential
  (gcd/add/sub/mul/quotRem/shl/shr vs ``java.math.BigInteger``).
* negative (-): refusals and fail-closed behaviour -- the over-budget
  two-level path is retained (never a giant single switch), the 512 B
  ``run`` cap and the ``requireShardEstimate``/``requireMethodCount``
  backstops stay, the negative-label guard stays, and the changed
  dispatcher lines carry no benchmark, module, or symbol names
  (INV-TEST-004).

Scope note: JVM wall-clock re-measurement on the shared host is
load-dominated (loadavg 50+ from concurrent fleet workers starves JIT
compilation entirely: zero ``ghcjvm``/``hs`` frames compiled in a
60-iteration run), so absolute ratios there are not evidence. Measurement
evidence here is (a) the audit's quiet-lane before numbers, (b) the
deterministic shape A/B on the built divmod artifact (Main 11 -> 1
``runRange`` helpers, harness 35 -> 4), and (c) the repo's own checks below.
A quiet-lane campaign re-measurement remains the follow-up before any claim
stronger than "restored last-known-good dispatch".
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
TIER1 = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfCompilerTier1Check.java"
TIER2 = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfAndDefectsTier2Check.java"
WAVE40 = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave40MethodSizeAndO2Check.java"
MAIN_HS = ROOT / "benchmarks/suite/tier2/integer-divmod/Main.hs"
HARNESS_HS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

WAVE40_CHECK = "ghcjvm.compiler.Wave40MethodSizeAndO2Check"
TIER1_CHECK = "ghcjvm.compiler.PerfCompilerTier1Check"
TIER2_CHECK = "ghcjvm.compiler.PerfAndDefectsTier2Check"
BIGNAT_CHECK = "ghcjvm.rts.NofibBignatLimbsCheck"

# INV-TEST-004 same-source pins: the exact canonical inputs both backends
# compile (Main.hs hash matches the campaign's canonical_source_sha256).
MAIN_HS_SHA256 = (
    "4fa35da9cac7e3e9d7530238a3b29c0c10960c236032f75ca189f046807a4848"
)
HARNESS_HS_SHA256 = (
    "56f0ce5943dccd8677164a45436721fdea7959168996baef2bb628da20243d3e"
)

# Native-oracle pins (pinned GHC -O1, --warmup 0 --iterations 2
# --bits 256 --pairs 2000): deterministic per seed, distinct across seeds.
ORACLE_SEED0 = "0"
ORACLE_SEED1 = "1"
ORACLE_CHECKSUM_SEED0 = "checksum 11206592"
ORACLE_CHECKSUM_SEED1 = "checksum 1242732378"

# Positive legs asserted on the Java checks this triad drives.
WAVE40_POSITIVE_LEGS = (
    "ok wave40: one helper per shard",
    "ok wave40: every runRange under HugeMethodLimit",
    "ok wave40: single-level emits no mid helpers",
    "ok wave40: one mid helper per group",
    "ok wave40: every runMid at/under FreqInlineSize",
    "ok wave40: run stays a small dispatcher",
    "ok wave40: Loader.check clean",
    "ok wave40: label 0 executes identically",
    "ok wave40: label 599 executes identically",
)
TIER1_SHARD_LEGS = (
    "ok tier1: RUN_SHARD_BLOCKS == 250",
    "ok tier1: run shard ~2500B under HugeMethodLimit",
)
TIER2_SHARD_LEGS = (
    "ok tier2: 4-shard run uses tableswitch",
    "ok tier2: 4-shard run guards negatives",
    "ok tier2: 3-shard run keeps ladder",
)

# Tier2 legs with known pre-existing failures on the base tree, unrelated to
# this slice (CAF <init> sharding, boot-doc collision). Any other FAIL line
# is a genuine regression of this slice.
KNOWN_PREEXISTING_FAIL_HINTS = (
    "D-074 908-pair",
    "D-123 collision",
)

# Benchmark/module/symbol names that must never appear in the changed
# dispatcher lines (INV-TEST-004 generality). The triad module itself names
# them; the production emitters must not.
FORBIDDEN_PRODUCTION_TOKENS = (
    "divmod",
    "DivMod",
    "quotRem",
    "pretty",
    "mandel",
    "hartel",
    '"fib"',
    '"tak"',
    '"nqueens"',
)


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


def _run_check(java: str, check: str,
               extra_cp: tuple[str, ...] = ()) -> subprocess.CompletedProcess[str]:
    cp = ":".join(str(ROOT / ".build" / rel)
                  for rel in ("jvm/rts", "jvm/compiler", "jvm/compiler-test")
                  + tuple(extra_cp))
    return subprocess.run(
        [java, "-Xmx2g", "-XX:ActiveProcessorCount=4", "-cp", cp, check],
        capture_output=True, text=True, timeout=280,
        cwd=str(ROOT))


def _sha256(path: Path) -> str:
    import hashlib

    return hashlib.sha256(path.read_bytes()).hexdigest()


def pinned_ghc() -> str | None:
    cand = os.environ.get("PINNED_GHC")
    if cand and Path(cand).is_file():
        return cand
    found = shutil.which("ghc")
    if found and Path(found).is_file():
        return found
    return None


def _build_native_oracle(tmp: Path) -> Path | None:
    ghc = pinned_ghc()
    if ghc is None:
        return None
    obj_dir = tmp / "obj"
    obj_dir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "divmod-native"
    proc = subprocess.run(
        [ghc, "--make", "-O1", "-ibenchmarks/harness", str(MAIN_HS),
         "-outputdir", str(obj_dir), "-o", str(binary)],
        capture_output=True, text=True, timeout=280, cwd=str(ROOT),
    )
    if proc.returncode != 0 or not binary.is_file():
        return None
    return binary


class RegressionSourceShape(unittest.TestCase):
    """Regression pins: the restored 250-block contract is in the sources."""

    def test_subjects_present(self) -> None:
        self.assertTrue(CLASS_LIMITS.is_file(), "missing: " + str(CLASS_LIMITS))
        self.assertTrue(CODEGEN.is_file(), "missing: " + str(CODEGEN))

    def test_shard_size_restored(self) -> None:
        text = CLASS_LIMITS.read_text(encoding="utf-8")
        self.assertIn("RUN_SHARD_BLOCKS = 250", text,
                      "restored contract must pin 250, not 24")
        self.assertNotIn("RUN_SHARD_BLOCKS = 24", text,
                        "the regressed 24-block value must be gone")

    def test_shard_count_table(self) -> None:
        text = TIER1.read_text(encoding="utf-8")
        # The table rows pin the 250-world shard boundaries; the driver
        # expression is shared by CompilerAbiCheck and Tier1 alike.
        for row in ("{249, 1}", "{250, 1}", "{251, 2}", "{500, 2}", "{501, 3}"):
            self.assertIn(row, text, "250-world boundary row missing: " + row)
        for row in ("{23, 1}", "{24, 1}", "{25, 2}", "{48, 2}", "{49, 3}"):
            self.assertNotIn(row, text, "24-world boundary row remains: " + row)

    def test_budget_is_huge_method_not_freq_inline(self) -> None:
        text = TIER1.read_text(encoding="utf-8")
        self.assertIn("run shard ~2500B under HugeMethodLimit", text)
        wave40 = WAVE40.read_text(encoding="utf-8")
        self.assertIn("shard envelope under HugeMethodLimit", wave40)
        self.assertIn("single-level emits no mid helpers", wave40)

    def test_valve_constants_untouched(self) -> None:
        text = CLASS_LIMITS.read_text(encoding="utf-8")
        self.assertIn("RUN_SINGLE_LEVEL_SHARDS_MAX = 24", text,
                      "two-level valve budget must stay")
        self.assertIn("RUN_MID_FANOUT = 16", text,
                      "mid fanout must stay 16")

    def test_no_benchmark_tokens_in_decision(self) -> None:
        def code_lines(text: str) -> str:
            return "\n".join(
                line for line in text.splitlines()
                if not line.strip().startswith(("*", "//")))

        window = code_lines(CLASS_LIMITS.read_text(encoding="utf-8"))
        window += "\n" + "\n".join(
            line for line in code_lines(CODEGEN.read_text(encoding="utf-8")).splitlines()
            if "RUN_SHARD_BLOCKS" in line or "RUN_SINGLE_LEVEL_SHARDS_MAX" in line
            or "RUN_MID_FANOUT" in line)
        for token in FORBIDDEN_PRODUCTION_TOKENS:
            self.assertNotIn(token, window)


class NativeOracleParity(unittest.TestCase):
    """Positive (+): the native divmod oracle is deterministic."""

    def test_same_source_shas(self) -> None:
        self.assertEqual(_sha256(MAIN_HS), MAIN_HS_SHA256,
                         "canonical integer-divmod source drifted")
        self.assertEqual(_sha256(HARNESS_HS), HARNESS_HS_SHA256,
                         "canonical harness source drifted")

    def test_two_seed_checksums(self) -> None:
        with tempfile.TemporaryDirectory(prefix="divmod-triad-") as raw:
            binary = _build_native_oracle(Path(raw))
            if binary is None:
                self.skipTest("no pinned GHC / native oracle build failed")
            outs: list[str] = []
            for seed in (ORACLE_SEED0, ORACLE_SEED1):
                proc = subprocess.run(
                    [str(binary), "--warmup", "0", "--iterations", "2",
                     "--seed", seed, "--bits", "256", "--pairs", "2000"],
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

    def test_wave40_single_level_and_valve_green(self) -> None:
        ok, java = _java_runs()
        if not ok:
            self.skipTest(java)
        proc = _run_check(java, WAVE40_CHECK)
        self.assertEqual(proc.returncode, 0, proc.stdout[-3000:])
        for leg in WAVE40_POSITIVE_LEGS:
            self.assertIn(leg, proc.stdout, "missing leg: " + leg)

    def test_tier1_shard_legs_green(self) -> None:
        ok, java = _java_runs()
        if not ok:
            self.skipTest(java)
        proc = _run_check(java, TIER1_CHECK)
        for leg in TIER1_SHARD_LEGS:
            self.assertIn(leg, proc.stdout, "missing leg: " + leg)
        fails = [line for line in proc.stdout.splitlines()
                 if line.startswith("FAIL ")
                 and ("shard" in line or "run count" in line
                      or "RUN_SHARD" in line)]
        self.assertEqual(fails, [],
                         "shard-leg failures: %s" % fails)

    def test_tier2_opt09_shapes_green(self) -> None:
        ok, java = _java_runs()
        if not ok:
            self.skipTest(java)
        proc = _run_check(java, TIER2_CHECK)
        for leg in TIER2_SHARD_LEGS:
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

    def test_bignat_differential_green(self) -> None:
        ok, java = _java_runs()
        if not ok:
            self.skipTest(java)
        check_class = (ROOT / ".build" / "jvm" / "rts-test"
                       / "ghcjvm" / "rts" / "NofibBignatLimbsCheck.class")
        if not check_class.is_file():
            self.skipTest("missing build class: %s" % check_class)
        cp = ":".join(str(ROOT / ".build" / rel)
                      for rel in ("jvm/rts", "jvm/rts-test"))
        proc = subprocess.run(
            [java, "-Xmx2g", "-cp", cp, BIGNAT_CHECK],
            capture_output=True, text=True, timeout=280, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0, proc.stdout[-3000:] + proc.stderr[-2000:])


class FailClosed(unittest.TestCase):
    """Negative (-): over-budget shapes refuse or stay two-level."""

    def test_over_budget_stays_two_level(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("private void runShardedTwoLevel", text,
                      "the over-budget two-level path must be retained")
        self.assertIn("helpers += (runShards + ClassLimits.RUN_MID_FANOUT - 1)",
                      text)

    def test_refusal_backstops_present(self) -> None:
        self.assertIn("ClassLimits.requireShardEstimate",
                      CODEGEN.read_text(encoding="utf-8"))
        self.assertIn("ClassLimits.requireMethodCount",
                      CODEGEN.read_text(encoding="utf-8"))
        wave40 = WAVE40.read_text(encoding="utf-8")
        self.assertIn("emission.runLen() >= 0 && emission.runLen() <= 512", wave40,
                      "the 512 B run-dispatcher cap check must stay")

    def test_no_mid_helpers_at_or_below_budget(self) -> None:
        wave40 = WAVE40.read_text(encoding="utf-8")
        self.assertIn("single-level emits no mid helpers", wave40)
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
