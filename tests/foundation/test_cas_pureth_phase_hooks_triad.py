# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the slot4b driver-hook fixes.

Two genuine defects, both reproduced live at HEAD before the fix:

1. ``CasPhaseHookAdapter`` check-then-act race (``CasStore.contains`` ->
   ``putScc`` outside any lock): ``CasPhaseHookAdapterCheck`` leg
   ``concurrentTransformsStayStable`` failed 8/15 stress iterations with
   ``FAILED one miss across all threads: want=1 got=2`` -- concurrent
   transforms both observed the store empty, both stored, both counted a
   miss. The fix makes ``reconcileScc`` single-flight under the store
   monitor, so one miss and the rest hits is exact across threads.

2. ``PureThPhaseHook`` raw-scan regression from splice-scoped admission
   (Batch 67 Slot 5): ``findImpurityWithDefines`` gated the banned-token
   table on ``hasExecutableSplice``, so the marker-free IO-heavy module
   in ``PureThPhaseHookCheck.plainAndIoHeavySourcesPass`` scanned clean
   and the leg failed with ``FAILED: impurity scan still sees tokens;
   markers decide`` (and ``socket x = 1`` in ``boundariesAndChaining``
   would fail the same way). The fix splits the readings: ``findImpurity``
   is the raw scan again (tokens decide, markers never gate it) while
   ``evaluateSourceWithEnv`` keeps the splice-scoped gate verdict
   (quotation-data and runtime-only units with no executable splice
   position still admit; ill-scoped shapes, unknown quasi-quoters, and
   live ``#error`` still fail closed).

Regression legs pin the exact failing-first signatures and the
source-level wiring; positive legs pin the miss/hit, publish, and
pure-splice behavior; negative legs pin the fail-closed refusals.
Java legs need ``java`` on PATH plus the fast-built classes
(``.build/jvm/{rts,compiler,compiler-test}``); source pins run
everywhere.
"""

import os
import shutil
import subprocess
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
CAS_ADAPTER_JAVA = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "driver" / "CasPhaseHookAdapter.java")
PURETH_HOOK_JAVA = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "driver" / "PureThPhaseHook.java")
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
COMPILER_TEST_CLASSES = REPO / ".build" / "jvm" / "compiler-test"

CAS_CHECK = "ghcjvm.compiler.driver.CasPhaseHookAdapterCheck"
PURETH_CHECK = "ghcjvm.compiler.driver.PureThPhaseHookCheck"

# Stress depth for the race regression: the pre-fix adapter failed
# 8/15 bare iterations, so 10 consecutive greens post-fix is evidence,
# not luck (each iteration already runs 8 threads x 25 transforms).
CAS_STRESS_ITERATIONS = int(os.environ.get("CAS_STRESS_ITERATIONS", "10"))


def _needs_java(test):
    if shutil.which("java") is None:
        test.skipTest("java not on PATH (run inside nix develop)")
    for classes in (RTS_CLASSES, COMPILER_CLASSES, COMPILER_TEST_CLASSES):
        if not classes.is_dir():
            test.skipTest("compiled JVM classes missing (%s); "
                          "run rts/compiler/compiler-test fast builds" % classes)


def _run_check(classname, timeout_s=120):
    cp = os.pathsep.join(
        str(p) for p in (RTS_CLASSES, COMPILER_CLASSES, COMPILER_TEST_CLASSES))
    try:
        proc = subprocess.run(
            ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
             "-cp", cp, classname],
            capture_output=True, text=True, timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return "TIMEOUT", "", "harness error: %s" % exc
    return proc.returncode, proc.stdout, proc.stderr


class CasPhaseHookAdapterTriad(unittest.TestCase):
    """Triad for the CAS phase-hook single-flight fix."""

    def test_regression_single_flight_wired(self):
        """The check-then-act sequence holds the store monitor."""
        src = CAS_ADAPTER_JAVA.read_text(encoding="utf-8")
        self.assertIn("synchronized (store)", src,
                      "reconcileScc must serialize contains/put/verify "
                      "under the store monitor")

    def test_regression_concurrent_miss_exactly_once(self):
        """The exact failing-first shape stays green under stress.

        Pre-fix: ``FAILED one miss across all threads: want=1 got=2``.
        """
        _needs_java(self)
        failures = []
        for i in range(CAS_STRESS_ITERATIONS):
            rc, out, err = _run_check(CAS_CHECK)
            combined = (out or "") + (err or "")
            if rc != 0 or "CasPhaseHookAdapterCheck: 9/9 legs green" not in combined:
                failures.append("iter %d rc=%s: %s"
                                % (i, rc, combined[-800:]))
        self.assertEqual([], failures,
                         "concurrent transforms must record exactly one "
                         "miss across %d iterations" % CAS_STRESS_ITERATIONS)

    def test_positive_miss_then_hit_and_publish(self):
        """First transform misses and stores; repeats hit; publish passes."""
        _needs_java(self)
        rc, out, err = _run_check(CAS_CHECK)
        combined = (out or "") + (err or "")
        self.assertEqual(0, rc, "check must pass: %s" % combined[-800:])
        for leg in ("first transform misses, unchanged repeats hit",
                    "semantic edit misses anew",
                    "publish gate passes while the store verifies",
                    "concurrent transforms stable"):
            self.assertIn(leg, combined,
                          "positive leg missing: %s" % leg)

    def test_negative_corrupt_and_null_refuse(self):
        """Corrupt envelopes, unreadable documents, and null wiring refuse."""
        _needs_java(self)
        rc, out, err = _run_check(CAS_CHECK)
        combined = (out or "") + (err or "")
        self.assertEqual(0, rc, "check must pass: %s" % combined[-800:])
        for leg in ("corrupt envelope refuses in transform",
                    "corrupt entry refuses at publish",
                    "null store rejected",
                    "root path rejected"):
            self.assertIn(leg, combined,
                          "negative leg missing: %s" % leg)
        # The unreadable-document refusal is asserted inside the
        # corruptEntryRefusesAtPublish leg (9/9 covers it) without its
        # own console line; pin the coverage at the source level so it
        # cannot be silently deleted.
        check_src = (REPO / "jvm" / "compiler" / "test" / "ghcjvm"
                     / "compiler" / "driver"
                     / "CasPhaseHookAdapterCheck.java").read_text(
                         encoding="utf-8")
        self.assertIn("unreadable document refuses", check_src)
        self.assertIn("Gone.jstg.json", check_src)


class PureThPhaseHookTriad(unittest.TestCase):
    """Triad for the PureTH raw-scan / gated-verdict split."""

    def test_regression_scan_split_wired(self):
        """Raw scan ungated; gate verdict splice-scoped."""
        src = PURETH_HOOK_JAVA.read_text(encoding="utf-8")
        self.assertIn("return scanImpurity(predefined, source, false)", src,
                      "findImpurity must run the raw scan (tokens decide)")
        self.assertIn("scanImpurity(predefined, source, true)", src,
                      "evaluateSource must keep the splice-scoped verdict")

    def test_regression_impurity_scan_sees_tokens(self):
        """The exact failing-first shape stays green.

        Pre-fix: ``FAILED: impurity scan still sees tokens; markers
        decide`` in ``plainAndIoHeavySourcesPass``.
        """
        _needs_java(self)
        rc, out, err = _run_check(PURETH_CHECK)
        combined = (out or "") + (err or "")
        self.assertEqual(0, rc, "check must pass: %s" % combined[-800:])
        self.assertIn("PureThPhaseHookCheck: 8/8 legs green", combined)
        self.assertIn("marker-free sources pass untouched", combined)

    def test_positive_marker_free_and_pure_pass(self):
        """Marker-free (even IO-heavy) sources pass; pure splices pass."""
        _needs_java(self)
        rc, out, err = _run_check(PURETH_CHECK)
        combined = (out or "") + (err or "")
        self.assertEqual(0, rc, "check must pass: %s" % combined[-800:])
        for leg in ("marker-free sources pass untouched",
                    "pure splices pass deterministically",
                    "blessed quoters pass, unknown quoters refuse",
                    "boundaries hold and chaining preserves verdicts"):
            self.assertIn(leg, combined,
                          "positive leg missing: %s" % leg)

    def test_negative_banned_and_illscoped_refuse(self):
        """Banned tokens, unknown quoters, and ill-scoped shapes refuse."""
        _needs_java(self)
        rc, out, err = _run_check(PURETH_CHECK)
        combined = (out or "") + (err or "")
        self.assertEqual(0, rc, "check must pass: %s" % combined[-800:])
        for leg in ("every banned token refuses",
                    "impure build refused end to end",
                    "radix, short-circuit, and decl splices agree",
                    "stringify, blue paint, and pattern splices agree"):
            self.assertIn(leg, combined,
                          "negative leg missing: %s" % leg)


if __name__ == "__main__":
    unittest.main()
