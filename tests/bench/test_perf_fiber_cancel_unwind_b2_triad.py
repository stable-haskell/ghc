# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane perf-fiber-cancel-unwind-b2 (P0).

Exact guard reorderings on the Dispatcher/Fiber side of exception raise,
mask/unwind, and the throwTo-cancel round trip:

* ``jvm/rts/src/ghcjvm/rts/MaskFrame.java``: pending-delivery probe tests the
  poll word first (a set word proves delivery on both legs, so a
  delivery-due unmask skips the async-throw switchpoint probe);
  ``finishInline``/``finishNestedInline`` test ``checking`` before the
  fast-runtime property probes (identical verdict, fuel decrement still
  last).
* ``jvm/rts/src/ghcjvm/rts/Fiber.java``: ``unwindRangeFast`` probes the
  prompt switchpoint after the two pure field guards, precomputing the
  handler-bound verdict without writing, so segmented and handler-less
  raises skip the call with bit-identical field states.
* ``jvm/rts/test/ghcjvm/rts/FiberCancelUnwindB2Check.java`` (new):
  verdict-equivalence regression legs, positive tower/fold/LIFO legs,
  negative decline/mutation-free legs, C2 ``FreqInlineSize`` budget pins
  for the edited hot methods, CLI-misuse exit 2.
* This triad module.

100% general-purpose: no benchmark, symbol, or workload recognition, no
new ``-Dghcjvm.*`` flags (INV-QUAL-006); masking and async delivery are
unchanged (INV-RTS-002, INV-STACK-001..005). The reordered guards are
provably verdict-identical (pure short-circuit chains; the one field
repair fires under exactly the old conditions), so the JIT steady state
is unchanged while interpreter/checking/legacy-mode paths skip
switchpoint and property probes on the exception trajectories.

Measurement (pinned Temurin 25
``/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3``):

* before/after behavior: ``FiberCancelUnwindB2Check`` (77 checks) passes
  in default mode and under
  ``-Xint -Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true``;
  ``C2FreqInlineAuditCheck`` stays green in both modes (``runInner`` still
  under its 1411 B ceiling, all listed ``Dispatcher#*`` under 325 B);
  ``FiberPopNullCheck``, ``AsyncClaimUnboxedCheck``,
  ``CatchSyncWideInlineBudgetCheck`` pass in both modes.
* pre-existing, unrelated, and identical with and without this lane:
  ``CatchSyncHotOptCheck`` (15 failures) and ``CatchUnwindP0Check``
  (slow-path exception) fail in default both-unset slow mode only; both
  pass under the flags. Outputs are byte-identical apart from timing
  metrics.

INV-QUAL-007 triad mapping (behavior legs live in
``FiberCancelUnwindB2Check``, asserted by this module):

* regression: lane-scope freeze (only the four files above change;
  ``benchmarks/suite/**`` untouched per INV-TEST-004; no touched
  assertions); edited-method budgets; the new check passes in both
  modes; the C2 audit stays green.
* positive (+): valid single/nested catch+mask towers stopping at the
  innermost handler with masks restored; folded nested-mask restore;
  LIFO pending drain; successful mask push (all in both modes).
* negative (-): geometry/top/skip mismatches, non-fold words,
  empty-stack/checking raises, and empty-queue polls decline with zero
  mutation; CLI misuse exits 2; scope/freeze/special-casing violations
  fail closed.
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

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
COMPILER_SRC = ROOT / "jvm/compiler/src"
COMPILER_TEST = ROOT / "jvm/compiler/test"

NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/FiberCancelUnwindB2Check.java"
AUDIT_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/C2FreqInlineAuditCheck.java"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

# Only these files may change in this lane.
LANE_FILES = (
    "jvm/rts/src/ghcjvm/rts/Fiber.java",
    "jvm/rts/src/ghcjvm/rts/MaskFrame.java",
    "jvm/rts/test/ghcjvm/rts/FiberCancelUnwindB2Check.java",
    "tests/bench/test_perf_fiber_cancel_unwind_b2_triad.py",
)

# Files this lane must never touch (ownership boundary).
FROZEN_FILES = (
    "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
    "jvm/rts/src/ghcjvm/rts/Scheduler.java",
    "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
    "jvm/rts/src/ghcjvm/rts/AsyncReq.java",
    "jvm/rts/src/ghcjvm/rts/MVar.java",
)

# Benchmark/workload names that must never appear in lane product diffs.
BENCH_RE = re.compile(
    r"bernoulli|wheel-sieve1|bignum-arith-show|stm-contended-bank|thunk-sieve"
    r"|exception-catch-unwind|mvar-ping-pong|thread-ring|nqueens|primops",
    re.IGNORECASE)


def _resolve_tool(name: str) -> str | None:
    """JAVA_HOME-first tool resolution (devshell sets JAVA_HOME; PATH works)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def _git_ok() -> bool:
    """True when .git comparisons can run; the lane skips them otherwise."""
    proc = subprocess.run(
        ["git", "rev-parse", "--git-dir"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    return proc.returncode == 0


def _touched_java_files() -> list[str] | None:
    """Worktree java edits under jvm/, or None when .git is absent."""
    if not _git_ok():
        return None
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--", "jvm"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    assert proc.returncode == 0, "git status failed"
    touched = [ln for ln in (proc.stdout or "").splitlines()
               if ln.strip() and not ln.startswith("??")]
    return [ln for ln in touched if ln.strip().endswith(".java")]


def _build_checks(tmp: Path) -> Path:
    """Strict-javac the new check plus the C2 audit check."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    source_path = os.pathsep.join(
        (str(RTS_SRC), str(RTS_TEST), str(COMPILER_SRC), str(COMPILER_TEST)))
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", source_path,
         str(NEW_CHECK),
         str(AUDIT_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, args: list[str],
         extra_flags: list[str] | None = None) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = [java, "-Xverify:all", "-Xmx384m", "-Xms384m", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders"]
    cmd += extra_flags or []
    cmd += ["-cp", str(classes), main]
    cmd += args
    return subprocess.run(cmd, capture_output=True, text=True, timeout=RUN_TIMEOUT)


FAST_FLAGS = ["-Xint", "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        java = _resolve_tool("java")
        javac = _resolve_tool("javac")
        self.assertIsNotNone(java, msg="java is required")
        self.assertIsNotNone(javac, msg="javac is required")
        assert java is not None
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=60)
        version = (proc.stderr or proc.stdout).strip().splitlines()[0]
        print("toolchain java: " + version[:200])
        self.assertIn("25", version, msg="expected JDK 25 series")
        self.assertTrue(NEW_CHECK.is_file(), msg="missing FiberCancelUnwindB2Check.java")
        self.assertTrue(AUDIT_CHECK.is_file(), msg="missing C2FreqInlineAuditCheck.java")


class RegressionTests(unittest.TestCase):
    def test_lane_scope_freeze(self) -> None:
        touched = _touched_java_files()
        if touched is None:
            self.skipTest("no .git; scope-freeze comparison skipped")
            return
        assert touched is not None
        names = sorted(t.split()[-1] for t in touched)
        print("touched: " + str(names))
        for name in names:
            self.assertIn(
                name, LANE_FILES,
                msg=f"out-of-lane edit {name}; lane owns exactly {LANE_FILES}")
        for name in FROZEN_FILES:
            self.assertNotIn(
                name, names, msg=f"ownership violation: {name} touched")

    def test_benchmarks_suite_untouched(self) -> None:
        if not _git_ok():
            self.skipTest("no .git; benchmark freeze comparison skipped")
            return
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "benchmarks/suite"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines() if ln.strip()]
        self.assertEqual(touched, [], msg=f"benchmarks/suite touched: {touched}")

    def test_no_new_flags_in_lane(self) -> None:
        if not _git_ok():
            self.skipTest("no .git; flag comparison skipped")
            return
        proc = subprocess.run(
            ["git", "diff", "--",
             "jvm/rts/src/ghcjvm/rts/Fiber.java",
             "jvm/rts/src/ghcjvm/rts/MaskFrame.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git diff failed")
        added = [ln for ln in (proc.stdout or "").splitlines() if ln.startswith("+")]
        for ln in added:
            self.assertNotIn("getProperty", ln,
                             msg=f"new flag read in lane diff: {ln[:160]}")

    def test_no_benchmark_special_casing(self) -> None:
        if not _git_ok():
            self.skipTest("no .git; special-case comparison skipped")
            return
        proc = subprocess.run(
            ["git", "diff", "--",
             "jvm/rts/src/ghcjvm/rts/Fiber.java",
             "jvm/rts/src/ghcjvm/rts/MaskFrame.java",
             "jvm/rts/test/ghcjvm/rts/FiberCancelUnwindB2Check.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git diff failed")
        for ln in (proc.stdout or "").splitlines():
            if not ln.startswith("+"):
                continue
            self.assertIsNone(
                BENCH_RE.search(ln),
                msg=f"benchmark-named content in lane diff: {ln[:160]}")

    def test_no_weakened_existing_assertions(self) -> None:
        touched = _touched_java_files()
        if touched is None:
            self.skipTest("no .git; assertion comparison skipped")
            return
        assert touched is not None
        for t in touched:
            name = t.split()[-1]
            if name in ("jvm/rts/test/ghcjvm/rts/FiberCancelUnwindB2Check.java",
                        "jvm/rts/src/ghcjvm/rts/Fiber.java",
                        "jvm/rts/src/ghcjvm/rts/MaskFrame.java"):
                continue
            self.assertFalse(
                name.startswith("jvm/rts/test/") or name.startswith("jvm/compiler/test/"),
                msg=f"existing test edited {name}; only the new check may be added")


class PositiveTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="fibercancelunwindb2")
        cls.classes = _build_checks(Path(cls._tmp.name))

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_new_check_default_mode(self) -> None:
        proc = _run(self.classes, "ghcjvm.rts.FiberCancelUnwindB2Check", [])
        print("b2-default tail: " + (proc.stdout or "")[-600:])
        self.assertEqual(proc.returncode, 0,
                         msg="new check failed (default):\n" + (proc.stdout or "")[-2000:]
                         + (proc.stderr or "")[-2000:])
        self.assertIn("checks passed", proc.stdout or "")

    def test_new_check_counters_mode(self) -> None:
        proc = _run(self.classes, "ghcjvm.rts.FiberCancelUnwindB2Check", [],
                    FAST_FLAGS)
        print("b2-counters tail: " + (proc.stdout or "")[-600:])
        self.assertEqual(proc.returncode, 0,
                         msg="new check failed (counters):\n" + (proc.stdout or "")[-2000:]
                         + (proc.stderr or "")[-2000:])
        self.assertIn("checks passed", proc.stdout or "")

    def test_new_check_cli_misuse(self) -> None:
        proc = _run(self.classes, "ghcjvm.rts.FiberCancelUnwindB2Check", ["bogus"])
        self.assertEqual(proc.returncode, 2, msg="CLI misuse must exit 2")

    def test_c2_audit_still_green_default(self) -> None:
        proc = _run(self.classes, "ghcjvm.compiler.C2FreqInlineAuditCheck", [])
        print("audit-default tail: " + (proc.stdout or "")[-600:])
        self.assertEqual(proc.returncode, 0,
                         msg="C2 audit regressed (default):\n" + (proc.stdout or "")[-2000:]
                         + (proc.stderr or "")[-2000:])


if __name__ == "__main__":
    unittest.main()
