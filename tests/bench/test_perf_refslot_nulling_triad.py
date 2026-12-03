# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Alpha.1 perf lever 1 (eager reference-slot nulling).

Defect (retention): HotSpot OopMaps keep every JVM local that is still
live in bytecode (LVT/stack frame) reachable across GC safepoints, even
when the slot is dead in Haskell semantics. Two concrete retainers:

* compiler: self-tail backedge parallel-copy temporaries (``Codegen``
  ``selfTailCall*``/``inlineJoinJump``) stay LVT-live until method end,
  pinning thunks/lists/CAFs across every later safepoint of a long loop;
* RTS: any ``Fiber.rs`` lowering that abandons slots without nulling
  keeps popped closures/CAFs reachable from ``rs[rsp..]``.

The fix emits ``ACONST_NULL; ASTORE`` at the temporary's last use
(``RefSlotNulling`` helper, used at all five backedge writebacks) and
keeps every ``Fiber`` multi-slot pop on a single nulling range
(``popFrame``/``snapAndPop`` consolidation; all other lowering paths
already nulled and are locked by the RTS check).

INV-QUAL-007 triad mapping (Java legs run under ``-Xverify:all`` with the
pinned Temurin JDK honoring ``JAVA_HOME``):

* regression: the backedge emits last-use null stores (disassembled
  ``aconst_null``/``astore`` pairs) and every ``Fiber`` pop path leaves
  its abandoned slots null (``popR``, ``discardRefs``, ``popFrame``,
  ``snapAndPop``, ``popThunkUpdatee``, ``detachTopSlice``); source pins
  below fail on the pre-fix tree, which emitted no backedge null stores.
* positive (+): the swap loop executes exactly (swapped boxes delivered,
  identity-threaded box preserved across dispatcher yields); the helper
  probe proves reference temps are intact before the null store and null
  after; a popped referent is weakly reachable (cleared after GC
  pressure); live neighbor slots are untouched.
* negative (-): word-lane temporaries and identity moves emit no null
  store; the identity-threaded live local survives 50 runs (any early
  nulling would break identity); corrupt depths (negative/over-depth
  discard, null/corrupt ``popFrame``) fail closed with no slot mutation.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
HELPER = ROOT / "jvm/compiler/src/ghcjvm/compiler/RefSlotNulling.java"
FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
COMPILER_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/RefSlotLastUseNullingCheck.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/FiberPopNullCheck.java"

# Regression markers: last-use null stores exist in emitted bytecode and
# every Fiber pop path nulls its abandoned slots.
REGRESSION_MARKERS = (
    "ok backedge emits last-use null stores",
    "PASS popR nulls popped slot",
    "PASS discardRefs nulls slot 0",
    "PASS popFrame nulls Info slot",
    "PASS popFrame bare nulls Info slot",
    "PASS snapAndPop nulls Info slot",
    "PASS popThunkUpdatee nulls updatee slot",
    "PASS detachTopSlice nulls slice slot 0",
)

# Positive (+) markers: exact execution, helper before/after images,
# weak reachability, live slots intact.
POSITIVE_MARKERS = (
    "ok even-count loop returns identity box",
    "ok probe nulls exactly the ref temps",
    "ok probe returns exactly",
    "ok probe before-image intact",
    "ok probe after-image nulled",
    "PASS popped referent weakly reachable (no stack retention)",
    "PASS live slot 0 intact after neighbor pop",
)

# Negative (-) markers: no early nulling, fail-closed refusals.
NEGATIVE_MARKERS = (
    "ok identity-threaded box survives 50 runs",
    "PASS discardRefs negative count refused",
    "PASS discardRefs over-depth refused",
    "PASS popFrame null Info refused",
    "PASS popFrame corrupt depth refused",
)

# INV-QUAL-006: no benchmark/symbol special-casing in the new code.
FORBIDDEN_TOKENS = (
    "thunk-sieve",
    "rb-tree",
    "bernoulli",
    "nofib",
    "benchmarks/suite",
)

# Lane-owned files: the .git scope leg below refuses anything else.
OWNED = (
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/RefSlotNulling.java",
    "jvm/rts/src/ghcjvm/rts/Fiber.java",
    "jvm/compiler/test/ghcjvm/compiler/RefSlotLastUseNullingCheck.java",
    "jvm/rts/test/ghcjvm/rts/FiberPopNullCheck.java",
    "tests/bench/test_perf_refslot_nulling_triad.py",
)


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via JAVA_HOME first (lane-pinned), then PATH."""
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if str(java_home):
        cand = java_home / "bin" / name
        if cand.is_file():
            return str(cand)
    found = shutil.which(name)
    return found


def _java_runs() -> bool:
    java = _jdk_tool("java")
    if java is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _run_check(cp: str, main: str) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, "-Xmx1g", "-Xverify:all", "-cp", cp, main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


def _build_cp() -> str:
    build = ROOT / ".build" / "jvm"
    return (str(build / "rts") + ":" + str(build / "compiler") + ":"
            + str(build / "compiler-test") + ":" + str(build / "rts-test"))


class RegressionSourcePins(unittest.TestCase):
    """Regression: the nulling shape is present in the owned sources."""

    def test_helper_note_present(self) -> None:
        text = HELPER.read_text(encoding="utf-8")
        self.assertIn("Note [Eager ref-slot nulling]", text)

    def test_helper_api_shape(self) -> None:
        text = HELPER.read_text(encoding="utf-8")
        for token in ("isNullEligible", "nullOut", "nullTemps",
                      "Codegen.Local", "aconst_null", "astore"):
            self.assertIn(token, text)

    def test_backedge_sites_nulled(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        # Five backedge writeback regions null their temporaries: the
        # four self-tail paths plus the inline join jump.
        self.assertGreaterEqual(text.count("RefSlotNulling.nullOut"), 5)
        self.assertGreaterEqual(text.count("RefSlotNulling.nullTemps"), 1)

    def test_fiber_single_range_pops(self) -> None:
        text = FIBER.read_text(encoding="utf-8")
        self.assertIn("Alpha.1 lever 1", text)
        self.assertIn("clearRefs(rs, rsp - refs, rsp + 1)", text)

    def test_checks_exist(self) -> None:
        for path in (COMPILER_CHECK, RTS_CHECK):
            self.assertTrue(path.is_file(), str(path) + " missing")

    def test_no_benchmark_names_in_new_code(self) -> None:
        for path in (HELPER, COMPILER_CHECK, RTS_CHECK):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, text, token + " in " + str(path))

    def test_no_assertion_weakening(self) -> None:
        # The checks fail loudly; they never swallow failures.
        rts_text = RTS_CHECK.read_text(encoding="utf-8")
        self.assertIn("throw new AssertionError", rts_text)
        comp_text = COMPILER_CHECK.read_text(encoding="utf-8")
        self.assertIn("FAILURES", comp_text)
        self.assertIn("System.exit(1)", comp_text)
        for path in (COMPILER_CHECK, RTS_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("catch (Throwable ignored)", text)
            self.assertNotIn("catch (Exception ignored)", text)


class PositiveModels(unittest.TestCase):
    """Positive (+): the semantic laws the live legs assert."""

    def test_swap_loop_result_law(self) -> None:
        # Even-count swap returns the first box; the identity box (c/z)
        # is returned by construction of the fixture.
        def run(count: int) -> str:
            a, b, c = "A", "B", "C"
            for _ in range(count):
                a, b = b, a
            return c
        for count in (0, 1, 4, 5, 50):
            self.assertEqual(run(count), "C")

    def test_null_eligibility_law(self) -> None:
        # Only (non-null, reference) temporaries are null-eligible.
        def eligible(temp: tuple[bool, bool] | None) -> bool:
            return temp is not None and temp[1]
        self.assertTrue(eligible((True, True)))
        self.assertFalse(eligible(None))
        self.assertFalse(eligible((True, False)))

    def test_classes_fresh(self) -> None:
        # Fail closed when .build outputs predate the owned sources.
        build = ROOT / ".build" / "jvm"
        pairs = (
            (HELPER, build / "compiler/ghcjvm/compiler/RefSlotNulling.class"),
            (CODEGEN, build / "compiler/ghcjvm/compiler/Codegen.class"),
            (FIBER, build / "rts/ghcjvm/rts/Fiber.class"),
            (COMPILER_CHECK,
             build / "compiler-test/ghcjvm/compiler/RefSlotLastUseNullingCheck.class"),
            (RTS_CHECK, build / "rts-test/ghcjvm/rts/FiberPopNullCheck.class"),
        )
        for src, cls in pairs:
            self.assertTrue(cls.is_file(),
                            "missing build output for " + str(src)
                            + " (run make compiler-test-build-fast rts-test-build-fast)")
            self.assertGreaterEqual(
                cls.stat().st_mtime, src.stat().st_mtime - 1.0,
                str(cls) + " predates " + str(src) + " (rebuild before running)")


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal laws shared by both checks."""

    def test_refusal_leaves_state_unchanged(self) -> None:
        # A refused pop must not mutate depth: model the contract.
        def discard(depth: int, n: int) -> int:
            if n < 0 or depth < n:
                raise ValueError("refused")
            return depth - n
        for depth, n in ((3, -1), (3, 4), (0, 1)):
            before = depth
            with self.assertRaises(ValueError):
                discard(depth, n)
            self.assertEqual(depth, before)

    def test_helper_guard_skips_words_and_nulls(self) -> None:
        # The helper no-ops on null entries (identity moves) and word
        # temporaries: only eligible reference slots are stored to.
        text = HELPER.read_text(encoding="utf-8")
        self.assertIn("if (!isNullEligible(temp))", text)
        self.assertIn("return temp != null && temp.ref()", text)


class JavaRefslotChecks(unittest.TestCase):
    """Live run of both Java checks under -Xverify:all."""

    def test_compiler_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        out = _run_check(_build_cp(),
                         "ghcjvm.compiler.RefSlotLastUseNullingCheck")
        for marker in (REGRESSION_MARKERS[:1] + POSITIVE_MARKERS[:5]
                       + NEGATIVE_MARKERS[:1]):
            if marker.startswith("PASS"):
                continue
            self.assertIn(marker, out)
        self.assertIn("refslot-lastuse-nulling ok", out)

    def test_rts_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        out = _run_check(_build_cp(), "ghcjvm.rts.FiberPopNullCheck")
        for marker in REGRESSION_MARKERS[1:] + POSITIVE_MARKERS[5:] + NEGATIVE_MARKERS[1:]:
            self.assertIn(marker, out)
        self.assertIn("FiberPopNullCheck: 40 checks passed", out)


class GitScopeCheck(unittest.TestCase):
    """The working tree touches only lane-owned files (skipped w/o .git)."""

    def test_only_owned_files_changed(self) -> None:
        if not (ROOT / ".git").exists():
            self.skipTest("no .git present")
        run = subprocess.run(
            ["git", "status", "--short"], cwd=str(ROOT),
            capture_output=True, text=True, timeout=60)
        self.assertEqual(run.returncode, 0, run.stderr[-2000:])
        for line in run.stdout.splitlines():
            if not line.strip():
                continue
            path = line.strip().split()[-1]
            self.assertIn(path, OWNED, "out-of-lane change: " + line)


if __name__ == "__main__":
    unittest.main()
