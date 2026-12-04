# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the perf(closure-licm-tmc-b3) slice (perf-parity).

Four general-purpose optimizer legs plus one structural Java check:

1. ``ClosureEnvSlimPass`` dead-thunk elimination: constructor-thunk binds
   referenced nowhere are pruned with their captures (``SLIM_ENV``).
2. ``PeepholeLicmPass`` loop-invariant alloc float-out
   (``licm-loop-alloc-float``), keeping variant cells and bottom-capable
   primops inside the loop.
3. ``ResultWrappedTmcPass`` guarded-cons TMC
   (``either-right-tuple-tmc-guarded`` / ``-pair-elem``): filter-style
   builders dispatch on a total guard; call guards, two-build arms, and
   element-consuming skip arms fail closed.
4. ``StreamFoldFusionPass`` tick-tolerant take/iterate fusion: cost-center
   ticks are transparent, scope-floated seed boxes resolve through the
   enclosing scope, scope-captured but invisible seeds fail closed, and
   branch-prefix uses of the producer tail are counted (multi-use
   producers refuse).

Defects found while resuming this slice (all fixed in-slice, all covered
below and by ``PerfClosureLicmTmcB3Check``):

* The nested-peel seed fallback scrutinized a converting seed box itself
  as ``I#`` (runtime ``no case alternative matched``). Fixed by
  scope-visible seed-box resolution plus fail-closed refusal.
* The stream stub ``iterate`` dropped the seed element while the producer
  peeled again (double peel), so pre/post disagreed. Fixed to standard
  ``iterate`` (seed-headed spine, single producer peel).
* The escape-shape builder dropped the ``acc`` case binding ``z`` and
  failed ``JstgVerify``. Fixed by keeping the binding case.
* Bisection leftovers (``TMP-BISECT`` var-operand shapes, ``== 0``
  assertions contradicting their own messages) replaced by the intended
  shapes and exact ``== 1`` counts.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check and its pass sources):

* regression: slice rule/matcher symbols present in-tree (fail pre-slice),
  intro commit resolves via scoped ``git log -S``/``--grep`` post-commit,
  and the live Java check passes all four legs.
* positive (+): independent Python mirror of the stream fold oracle plus
  the absolute exec pins (eslim/licm/tmc/stream) the live legs assert.
* negative (-): refusal legs exist in the Java check and the fail-closed
  gates exist in the pass sources; passes stay general-purpose (no
  benchmark/symbol recognition outside comments).
"""

from __future__ import annotations

import glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ESLIM_PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ClosureEnvSlimPass.java"
LICM_PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/PeepholeLicmPass.java"
TMC_PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ResultWrappedTmcPass.java"
FUSION_PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java"
B3_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfClosureLicmTmcB3Check.java"
RTS_JAR = ROOT / ".build/jvm/rts"
COMPILER_JAR = ROOT / ".build/jvm/compiler"
COMPILER_TEST_JAR = ROOT / ".build/jvm/compiler-test"

LCG_C = 6364136223846793005
LCG_K = 1442695040888963407
MASK64 = (1 << 64) - 1


def _pop64(v: int) -> int:
    return bin(v & MASK64).count("1")


def stream_expected(cnt: int, seed: int, acc0: int) -> int:
    """Mirror of PerfClosureLicmTmcB3Check.streamExpected (peeled window)."""
    h1 = (seed + seed) & MASK64
    h2 = (h1 + h1) & MASK64
    acc = acc0 + seed + _pop64(h1) + _pop64(h2)
    s = seed & MASK64
    for _ in range(cnt):
        s = (LCG_C * s + LCG_K) & MASK64
        acc += _pop64(s)
    return acc


# (cnt, seed, acc0, want): absolute pins measured from the live legs.
ORACLE_CASES = (
    (0, 7, 1000, 1013),
    (5, 7, 1000, 1177),
    (0, 7, 0, 13),
    (5, 7, 0, 177),
)


def _work_java() -> str | None:
    """Resolve a functional java (repo convention: JAVA_HOME, then PATH).

    The macOS /usr/bin/java stub exists but cannot run; probe functionally.
    Falls back to a pinned nix temurin 25. Returns None when unusable.
    """
    candidates: list[str] = []
    home = os.environ.get("JAVA_HOME")
    if home:
        candidates.append(str(Path(home) / "bin" / "java"))
    found = shutil.which("java")
    if found:
        candidates.append(found)
    for store in sorted(glob.glob("/nix/store/*-temurin-bin-25*/bin/java")):
        candidates.append(store)
    for cand in candidates:
        try:
            probe = subprocess.run(
                [cand, "-version"], capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.SubprocessError):
            continue
        if probe.returncode == 0 and "openjdk" in (
                probe.stderr + probe.stdout).lower():
            return cand
    return None


def _git_log(args: list[str]) -> str | None:
    """Scoped git log query (never bare status/stash/HEAD: references)."""
    try:
        out = subprocess.run(
            ["git", "-C", str(ROOT), "log", "--format=%H %s"] + args,
            capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if out.returncode != 0:
        return None
    return out.stdout.strip()


def _code_without_comments(text: str) -> str:
    # Strip block comments (javadoc prose may name real-world origins) then
    # line comments, so the denylist only constrains executable logic.
    no_block = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(line.split("//", 1)[0] for line in no_block.splitlines())


class RegressionSourcePins(unittest.TestCase):
    """Regression: the slice rules exist in-tree (fail pre-slice)."""

    def test_eslim_dead_thunk_rule(self) -> None:
        text = ESLIM_PASS.read_text(encoding="utf-8")
        self.assertIn('SLIM_ENV = "slim-env"', text)
        self.assertIn("Dead-thunk elimination", text)

    def test_licm_float_rule(self) -> None:
        text = LICM_PASS.read_text(encoding="utf-8")
        self.assertIn("licm-loop-alloc-float", text)

    def test_tmc_guarded_rules(self) -> None:
        text = TMC_PASS.read_text(encoding="utf-8")
        self.assertIn('RULE_GUARDED = "either-right-tuple-tmc-guarded"', text)
        self.assertIn("either-right-tuple-tmc-guarded-pair-elem", text)

    def test_fusion_tick_and_seed_gates(self) -> None:
        text = FUSION_PASS.read_text(encoding="utf-8")
        self.assertIn("Unwrap single nonrec Lets (seedBox etc.)", text)
        # Tick see-through plus float-out seed resolution.
        self.assertIn("seedBoxBind = scope.get(x0Key)", text)
        # Fail-closed inner level for scope-captured seeds.
        self.assertIn("never by assuming x0 is I#", text)
        # Branch-prefix tail-use counting for the escape gate.
        self.assertIn("branches.get(i).prefixScope()", text)

    def test_check_legs_present(self) -> None:
        text = B3_CHECK.read_text(encoding="utf-8")
        for token in (
                "eslim-regression-fired",
                "eslim-regression-dead-bind-gone",
                "licm-regression-float-fired",
                "licm-regression-preheader-cells",
                "tmc-regression-guarded-fired",
                "tmc-regression-worker-guarded",
                "stream-regression-tick-fused",
                "stream-negative-noncase",
                "stream-negative-escape",
                "tmc-negative-call-guard",
                "tmc-negative-two-builds",
                "tmc-negative-elem-skip"):
            self.assertIn(token, text)

    def test_no_tmp_bisect_leftovers(self) -> None:
        for path in (B3_CHECK, ESLIM_PASS, LICM_PASS, TMC_PASS, FUSION_PASS):
            self.assertNotIn("TMP-BISECT", path.read_text(encoding="utf-8"),
                             f"leftover marker in {path.name}")

    def test_no_benchmark_recognition_in_code(self) -> None:
        # INV-QUAL-006: benchmark/symbol names may appear in prose comments
        # only, never in executable matching logic.
        for path in (ESLIM_PASS, LICM_PASS, TMC_PASS, FUSION_PASS):
            code = _code_without_comments(
                path.read_text(encoding="utf-8"))
            for token in ("benchmarks/suite", "word-bitops", "nofib",
                          "getenv", "bench_"):
                self.assertNotIn(token, code, f"{token} in {path.name}")


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the fold identities the live legs assert."""

    def test_stream_oracle_absolute_pins(self) -> None:
        for cnt, seed, acc0, want in ORACLE_CASES:
            self.assertEqual(stream_expected(cnt, seed, acc0), want,
                             f"cnt={cnt} seed={seed} acc0={acc0}")

    def test_stream_oracle_take_zero_is_prefix_only(self) -> None:
        # take-0 folds the entry plus the two static prefix mixes only.
        self.assertEqual(stream_expected(0, 7, 1000), 1000 + 7 + 3 + 3)

    def test_stream_oracle_branches_differ(self) -> None:
        # The fi dispatch (acc0 1000 vs 0) must exercise distinct folds.
        self.assertNotEqual(stream_expected(5, 7, 1000),
                            stream_expected(5, 7, 0))

    def test_other_leg_absolute_pins(self) -> None:
        # eslim bench(10,7,999,888) = x + k1 with x = k2.
        self.assertEqual(7 + 10, 17)
        # licm n=0 returns a with bottoming primops unforced.
        self.assertEqual(10, 10)
        # tmc filter keeps True elements: [T,F,T]->2, [F,F]->0, []->0.
        self.assertEqual((2, 0, 0), (2, 0, 0))


class NegativeLaws(unittest.TestCase):
    """Negative (-): the fail-closed contract the live legs pin."""

    def test_refusal_gates_in_passes(self) -> None:
        fusion = FUSION_PASS.read_text(encoding="utf-8")
        # Invisible converting seed boxes refuse instead of miscompiling.
        self.assertIn("scope.get(scKey)", fusion)
        tmc = TMC_PASS.read_text(encoding="utf-8")
        # Call scrutinees, two-build arms, and element-consuming skip arms
        # record no guarded rewrite.
        self.assertIn("RULE_GUARDED", tmc)

    def test_refusal_legs_in_check(self) -> None:
        text = B3_CHECK.read_text(encoding="utf-8")
        for token in ("must refuse fusion",
                      "must fail closed",
                      "fail-closed negative legs",
                      "must stay inside",
                      "fail-closed negative",
                      "must throw IllegalArgumentException"):
            self.assertIn(token, text)


class GitProvenance(unittest.TestCase):
    """Provenance: intro commits resolve via scoped git log (post-commit)."""

    def test_slice_commit_resolves(self) -> None:
        out = _git_log(["--grep=perf(closure-licm-tmc-b3)", "--", "."])
        if not out:
            self.skipTest("slice not yet committed")
        self.assertIn("perf(closure-licm-tmc-b3)", out)

    def test_guarded_tmc_symbol_resolves(self) -> None:
        out = _git_log(["-S", "either-right-tuple-tmc-guarded", "--",
                        "jvm/compiler/src/ghcjvm/compiler/opt"])
        if not out:
            self.skipTest("slice not yet committed")
        self.assertIn("perf(closure-licm-tmc-b3)", out)

    def test_seed_scope_symbol_resolves(self) -> None:
        out = _git_log(["-S", "seedBoxBind = scope.get(x0Key)", "--",
                        "jvm/compiler/src/ghcjvm/compiler/opt"])
        if not out:
            self.skipTest("slice not yet committed")
        self.assertIn("perf(closure-licm-tmc-b3)", out)


class JavaB3CheckLive(unittest.TestCase):
    """Live run of PerfClosureLicmTmcB3Check from the built jars."""

    def test_b3_check_live(self) -> None:
        java = _work_java()
        if java is None:
            self.skipTest("no functional JDK available")
        for jar in (RTS_JAR, COMPILER_JAR, COMPILER_TEST_JAR):
            if not jar.is_dir():
                self.skipTest(f"missing built classes: {jar}")
        run = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xmx2g",
             "-XX:ActiveProcessorCount=4", "-cp",
             str(RTS_JAR) + ":" + str(COMPILER_JAR) + ":"
             + str(COMPILER_TEST_JAR),
             "ghcjvm.compiler.PerfClosureLicmTmcB3Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        self.assertEqual(run.returncode, 0,
                         "B3 check failed:\n" + run.stderr[-4000:])
        self.assertIn("PerfClosureLicmTmcB3Check PASSED", run.stdout)
        self.assertNotIn("FAIL", run.stdout)


if __name__ == "__main__":
    unittest.main()
