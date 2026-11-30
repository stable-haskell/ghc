# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the RTS STM / throwTo / MVar defect cluster.

Three RTS checks regressed together (job-0003):

* ``ghcjvm.rts.Wave29AXConcurrencyAndCancelSub2xCheck`` — the
  ``finishInlineSingleCap`` hot STM entry blew the ``< 250`` bytecode
  budget (``311``), so C2/Graal can no longer inline it.
* ``ghcjvm.rts.Wave29WLazyPendingDirectThrowToCheck`` — the lazy
  ``Fiber.pending`` queue was nulled eagerly on drain, breaking the
  emptied-but-live contract (slow-path throwTo delivery must leave a
  non-null empty deque until ``releaseDoneStorage`` scrubs it).
* ``ghcjvm.rts.Wave7StmMVarPerfCheck`` — white-box inline/overflow shape
  assertions observed scrubbed post-finish logs, and the 5/6/8-TVar
  overflow expectations predated the 8-slot inline widening.

Regression: the exact leg names below are the failing-first pin — they
fail before the fix (budget ``311``, ``pending=null`` after drain,
``inlineSize=0`` / missing overflow maps) and pass after. The suite
names each check class so the Java-gating tests observe a whole-token
mention.

Positive (+): valid boundary and real-corpus inputs across the repaired
paths — 1/2/3/5/8-TVar inline commits (read-only, write-only,
read-then-write, both lock orders), the 9th-TVar spill and 16-TVar
overflow commits, single-capability 200-transfer conservation, MVar
ping-pong/ring conservation, fused and slow-path throwTo delivery to
ready/MVar-parked/timer-parked fibers with identical verdicts.

Negative (-): corrupt, out-of-range, and illegal schedules fail closed
deterministically — stale 2/3/9-TVar transactions abort with zero
partial publication, empty-read-set retry aborts, masked-uninterruptible
throwTo parks the sender with no raise, lost-timer throwTo defers, null
sender/target/exception throw ``NullPointerException``, and double
cancel is an idempotent no-op.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
BUILD_ROOT = ROOT / ".build"
RTS_SRC = ROOT / "jvm" / "rts" / "src"
FIBER_SRC = RTS_SRC / "ghcjvm" / "rts" / "Fiber.java"
STMTXN_SRC = RTS_SRC / "ghcjvm" / "rts" / "StmTxn.java"
WAVE7_CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "Wave7StmMVarPerfCheck.java"
WAVE29AX_CHECK = (
    ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
    / "Wave29AXConcurrencyAndCancelSub2xCheck.java"
)
WAVE29W_CHECK = (
    ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
    / "Wave29WLazyPendingDirectThrowToCheck.java"
)

# Exact regression pins: each must print with an "ok " marker when green.
WAVE29AX_PINS = (
    "ok bytecode finishInlineSingleCap<250",
    "ok singlecap 200 transfers commit",
    "ok singlecap conservation",
    "ok 2tvar 500 transfers commit",
    "ok stale 2tvar aborts",
    "ok abort published nothing",
    "ok throwto delivered",
)
WAVE29W_PINS = (
    "ok w29w-lazy-emptied-live",
    "ok w29w-ready-no-pending",
)
# The zero-alloc round-trip legs only run fused (fast mode); default mode
# records an explicit skip leg instead.
WAVE29W_DEFAULT_PINS = WAVE29W_PINS + ("ok w29w-alloc-default-skip",)
WAVE29W_FAST_PINS = WAVE29W_PINS + (
    "ok w29w-alloc-mvar-zero",
    "ok w29w-alloc-timer-zero",
)
WAVE7_PINS = (
    "ok five-inline-size",
    "ok eight-inline-size",
    "ok nine-commit",
    "ok nine-overflow-reads",
    "ok sixteen-overflow-reads",
    "ok race-inline-inline-size",
    "ok race9-abort",
    "ok race9-writer-value",
    "ok abort-read-retained",
    "ok bank-sum-conserved",
)


def _java_runs() -> bool:
    java = shutil.which("java")
    if java is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _ensure_built() -> None:
    """Rebuild rts + rts-test outputs when any owned source is newer."""
    markers = (
        BUILD_ROOT / "jvm" / "rts" / "ghcjvm" / "rts" / "StmTxn.class",
        BUILD_ROOT / "jvm" / "rts-test" / "ghcjvm" / "rts"
        / "Wave7StmMVarPerfCheck.class",
    )
    if all(m.is_file() for m in markers):
        newest_out = max(m.stat().st_mtime for m in markers)
        stale = False
        for src in (FIBER_SRC, STMTXN_SRC, WAVE7_CHECK, WAVE29AX_CHECK, WAVE29W_CHECK):
            if src.stat().st_mtime > newest_out:
                stale = True
                break
        if not stale:
            return
    for module in ("rts", "rts-test"):
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "jvm_module_build_fast.py"), module],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        assert proc.returncode == 0, \
            "fast build failed (%s):\n%s%s" % (module, proc.stdout[-2000:], proc.stderr[-2000:])
    # Wave10MVarFastPathCheck loads compiler classes (same cp as the
    # Makefile gate); build them once when absent.
    if not (BUILD_ROOT / "jvm" / "compiler").is_dir():
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "jvm_module_build_fast.py"), "compiler"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        assert proc.returncode == 0, \
            "fast build failed (compiler):\n%s%s" % (
                proc.stdout[-2000:], proc.stderr[-2000:])


def _run_check(check_class: str, fast: bool = False,
               extra_cp: tuple = ()) -> "subprocess.CompletedProcess[str]":
    args = ["--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-XX:ActiveProcessorCount=4"]
    if fast:
        args.append("-Dghcjvm.fastRuntime=true")
    cp = ":".join([str(BUILD_ROOT / "jvm" / "rts"),
                   *[str(BUILD_ROOT / p) for p in extra_cp],
                   str(BUILD_ROOT / "jvm" / "rts-test")])
    return subprocess.run(
        [shutil.which("java"), *args, "-cp", cp, check_class],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)


def _assert_green(test: unittest.TestCase, proc: "subprocess.CompletedProcess[str]",
                  pins: tuple, mode: str) -> None:
    errmsg = "Java check failed (%s):\n%s%s" % (mode, proc.stdout[-4000:], proc.stderr[-4000:])
    test.assertEqual(proc.returncode, 0, errmsg)
    test.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)
    for pin in pins:
        test.assertIn(pin, proc.stdout, "missing leg marker (%s): %s" % (mode, pin))


def _method_body(src: str, signature: str) -> str:
    """Return the brace-balanced body of the Java method at ``signature``."""
    start = src.index(signature)
    depth = 0
    for i in range(start, len(src)):
        if src[i] == "{":
            depth += 1
        elif src[i] == "}":
            depth -= 1
            if depth == 0:
                return src[start:i + 1]
    raise AssertionError("unbalanced braces for: " + signature)


class DefectSourcePins(unittest.TestCase):
    def test_fiber_poll_keeps_emptied_deque(self) -> None:
        """pollAsync must not null the deque; only drain/release scrub."""
        src = FIBER_SRC.read_text(encoding="utf-8")
        m = re.search(
            r"AsyncReq pollAsync\(\) \{.*?\n  \}", src, re.DOTALL)
        self.assertIsNotNone(m, "pollAsync body not found")
        self.assertNotIn("pending = null", m.group(0),
                         "pollAsync must keep the emptied deque allocated")

    def test_singlecap_validation_outlined(self) -> None:
        """finishInlineSingleCap delegates validation to the cold outline."""
        src = STMTXN_SRC.read_text(encoding="utf-8")
        self.assertIn("readsValidSingleCapPlain(n)", src,
                      "hot entry must call the outlined validator")
        body = _method_body(
            src, "private Outcome finishInlineSingleCap(int n) {")
        self.assertNotIn("versionPlain()", body,
                        "validation chain must live in the outline, not the hot entry")

    def test_bytecode_budget_not_weakened(self) -> None:
        """INV-TEST-003: the < 250 bound on finishInlineSingleCap stays."""
        check = WAVE29AX_CHECK.read_text(encoding="utf-8")
        self.assertIn('checkBudget(stm, "finishInlineSingleCap", 250);', check)

    def test_wave7_retention_and_spill_boundary(self) -> None:
        """Wave7 inspects post-finish logs (retention on) with a 9-TVar spill."""
        check = WAVE7_CHECK.read_text(encoding="utf-8")
        self.assertIn("StmTxn.setRetainLogForInspection(true);", check)
        self.assertIn("TVar[] nine = new TVar[9];", check)
        self.assertIn('checkOverflow(txn9, "nine");', check)


class JavaDefectChecks(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java on PATH: live legs deferred to a JDK gate")
        _ensure_built()

    def test_wave29ax_green(self) -> None:
        _assert_green(self, _run_check(
            "ghcjvm.rts.Wave29AXConcurrencyAndCancelSub2xCheck"), WAVE29AX_PINS, "default")

    def test_wave29w_green_default(self) -> None:
        _assert_green(self, _run_check(
            "ghcjvm.rts.Wave29WLazyPendingDirectThrowToCheck"),
            WAVE29W_DEFAULT_PINS, "default")

    def test_wave29w_green_fast(self) -> None:
        _assert_green(self, _run_check(
            "ghcjvm.rts.Wave29WLazyPendingDirectThrowToCheck", fast=True),
            WAVE29W_FAST_PINS, "fastRuntime")

    def test_wave7_green(self) -> None:
        _assert_green(self, _run_check(
            "ghcjvm.rts.Wave7StmMVarPerfCheck"), WAVE7_PINS, "default")

    def test_wave10_mvar_no_regression(self) -> None:
        # Same classpath as the Makefile gate (needs jvm/compiler classes).
        proc = _run_check("ghcjvm.rts.Wave10MVarFastPathCheck",
                          extra_cp=("jvm/compiler",))
        self.assertEqual(proc.returncode, 0,
                         "Wave10MVarFastPathCheck regressed:\n%s%s"
                         % (proc.stdout[-4000:], proc.stderr[-4000:]))
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (Wave10)")


if __name__ == "__main__":
    unittest.main()
