# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Wave-147 RTS
array/allocation-limit cluster (Wave-1 cluster ``[27]``).

Scope: ``array/should_run`` empty/accumulated-array bounds, indexing and
freeze shapes (``arr006``, ``arr010``) plus TSO allocation-limit tracking
with async ``AllocationLimitExceeded`` delivery (``allocLimit1``,
``allocLimit3``), all in ``jvm/rts/src``.

Defects (both fail-open holes, fixed generally with zero per-test special
casing and zero new flags):

* ``HsArray.copyTo`` skipped every range check for an empty copy while
  ``ghcjvm.checkPrimBounds`` was set, so an out-of-range (even negative)
  zero-length copy was silently accepted in the checking lane. Every copy
  now validates identically on every flag setting (end-exact offsets pass;
  negative and past-end offsets refuse), the D-141 house rule pinned for
  the byte-array copies in ``ByteArrayOps``. See Note [Empty-copy
  validation parity] in ``HsArray``.
* ``rts_enableThreadAllocationLimit`` /
  ``rts_disableThreadAllocationLimit`` returned silently when the carrier
  did not resolve to a ``ThreadId`` holder or ``Fiber``, leaving the
  program running without (or with) its requested limit instead of failing
  closed at the arming site. Unresolvable carriers now refuse loudly with
  ``REFUSED``. See Note [Limit-carrier fail-closed arming] in
  ``MallocOps``.

Regression legs pin both Notes and run the two Java harnesses green
(``ArrAllocLimitClusterCheck``: 46 cases; ``ArrayPrimopsHotPathCheck``:
57 cases). Positive (+) legs assert the exact ``arr006`` empty-array
lifecycle, the ``arr010`` accumulate/freeze/read values, and the full
limit flow (set, FFI arm, charge past zero, safe-point trip with the exact
limit payload and grace reset, masked deferral, post-unmask delivery, FFI
disarm). Negative (-) legs prove the old skips are gone from the sources
and that corrupt carriers, out-of-range indices and null fibers refuse
deterministically at runtime with counters and flags untouched.

Scope (``INV-TEST-001..004``): this triad pins the RTS sources plus the
two ``jvm/rts/test`` harnesses under ``-Xverify:all`` in both JVM modes.
Upstream ``.T`` files, goldens and thresholds are read, never edited.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

HSARRAY = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "HsArray.java"
MALLOCOPS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "MallocOps.java"
CLUSTER_SRC = (
    ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
    / "ArrAllocLimitClusterCheck.java"
)
HOTPATH_SRC = (
    ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
    / "ArrayPrimopsHotPathCheck.java"
)

BUILD = ROOT / ".build"
RTS_CLASSES = BUILD / "jvm" / "rts"
TEST_CLASSES = BUILD / "jvm" / "rts-test"
CLUSTER_CLASS = TEST_CLASSES / "ghcjvm" / "rts" / "ArrAllocLimitClusterCheck.class"
HOTPATH_CLASS = TEST_CLASSES / "ghcjvm" / "rts" / "ArrayPrimopsHotPathCheck.class"

CHECK_TIMEOUT_S = 300


def java_bin() -> str | None:
    """Temurin 25 java when available, else PATH java, else None."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("java")


def run_child(argv: list[str], timeout_s: int) -> tuple[int, str]:
    """Run a child process, capturing combined text output."""
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(ROOT),
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def have_classes() -> str | None:
    """None when the built RTS+rtest classes exist, else a skip reason."""
    if java_bin() is None:
        return "no java on PATH and no JAVA_HOME java"
    for classes in (RTS_CLASSES, TEST_CLASSES):
        if not classes.is_dir():
            return f"{classes.relative_to(ROOT)} not built here"
    for check in (CLUSTER_CLASS, HOTPATH_CLASS):
        if not check.is_file():
            return f"{check.name} not built here (.build/jvm/rts-test)"
    return None


def run_check(main: str, extra_flags: list[str]) -> tuple[int, str]:
    """Run one RTS harness under -Xverify:all."""
    cp = os.pathsep.join([str(TEST_CLASSES), str(RTS_CLASSES)])
    return run_child(
        [java_bin(), "-Xmx1g", "-Xverify:all", *extra_flags,
         "-cp", cp, main],
        CHECK_TIMEOUT_S,
    )


def code_text(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(line.split("//", 1)[0] for line in text.splitlines())


class ArrAllocLimitRegressionTests(unittest.TestCase):
    """Regression legs: the two failing-first holes stay closed."""

    def test_empty_copy_parity_note_pinned(self) -> None:
        text = HSARRAY.read_text(encoding="utf-8")
        self.assertIn("Note [Empty-copy validation parity]", text,
                      "regression: HsArray lost the parity Note")
        self.assertIn("See Note [Empty-copy validation parity]", text,
                      "regression: HsArray lost the See Note marker")

    def test_limit_carrier_note_pinned(self) -> None:
        text = MALLOCOPS.read_text(encoding="utf-8")
        self.assertIn("Note [Limit-carrier fail-closed arming]", text,
                      "regression: MallocOps lost the arming Note")
        self.assertIn("See Note [Limit-carrier fail-closed arming]", text,
                      "regression: MallocOps lost the See Note marker")

    def test_cluster_check_runs_green(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_check(
            "ghcjvm.rts.ArrAllocLimitClusterCheck", [])
        self.assertEqual(
            code, 0, f"regression: ArrAllocLimitClusterCheck failed:\n{output}")
        self.assertIn("arr-alloc-limit-cluster-cases 46", output,
                      f"regression: harness did not pass:\n{output}")

    def test_hotpath_check_runs_green(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_check(
            "ghcjvm.rts.ArrayPrimopsHotPathCheck", [])
        self.assertEqual(
            code, 0, f"regression: ArrayPrimopsHotPathCheck failed:\n{output}")
        self.assertIn("array-primops-hotpath-cases 57", output,
                      f"regression: harness did not pass:\n{output}")


class ArrAllocLimitPositiveTests(unittest.TestCase):
    """Positive (+) legs: valid, boundary and testsuite-mirror inputs."""

    def _cluster_output(self) -> str:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_check(
            "ghcjvm.rts.ArrAllocLimitClusterCheck", [])
        self.assertEqual(code, 0, f"positive: cluster run failed:\n{output}")
        return output

    def test_arr006_empty_lifecycle(self) -> None:
        output = self._cluster_output()
        for needle in ("ok arr006:length-zero",
                       "ok arr006:freeze-alias",
                       "ok arr006:frozen-length",
                       "ok arr006:copy-empty-end-exact",
                       "ok arr006:thaw-alias"):
            self.assertIn(needle, output,
                          f"positive: arr006 leg missing: {needle}\n{output}")

    def test_arr010_accumulate_exact(self) -> None:
        output = self._cluster_output()
        for needle in ("ok arr010:accum-exact",
                       "ok arr010:sizeof",
                       "ok arr010:thaw-alias-visible",
                       "ok arr010:copy-independent"):
            self.assertIn(needle, output,
                          f"positive: arr010 leg missing: {needle}\n{output}")

    def test_alloclimit1_track_and_deliver(self) -> None:
        output = self._cluster_output()
        for needle in ("ok alloclimit1:enable-returns-null",
                       "ok alloclimit1:counter-negative",
                       "ok alloclimit1:poll-raises",
                       "ok alloclimit1:payload-is-limit",
                       "ok alloclimit1:grace-reset",
                       "ok alloclimit1:disable"):
            self.assertIn(needle, output,
                          f"positive: allocLimit1 leg missing: {needle}\n{output}")

    def test_alloclimit3_masked_deferral(self) -> None:
        output = self._cluster_output()
        for needle in ("ok alloclimit3:masked-defers",
                       "ok alloclimit3:masked-resets-counter",
                       "ok alloclimit3:unmasked-raises",
                       "ok alloclimit3:payload-is-limit"):
            self.assertIn(needle, output,
                          f"positive: allocLimit3 leg missing: {needle}\n{output}")

    def test_green_under_fast_runtime(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_check(
            "ghcjvm.rts.ArrAllocLimitClusterCheck",
            ["-Dghcjvm.allowUserFfi=true"])
        self.assertEqual(
            code, 0, f"positive: fastRuntime run failed:\n{output}")
        self.assertIn("arr-alloc-limit-cluster-cases 46", output,
                      f"positive: fastRuntime harness did not pass:\n{output}")


class ArrAllocLimitNegativeTests(unittest.TestCase):
    """Negative (-) legs: out-of-contract shapes fail closed."""

    def test_no_zero_length_skip_in_hsarray(self) -> None:
        # Negative: the old flag-gated empty-copy shortcut must be gone;
        # copyTo validates unconditionally on every flag setting.
        text = HSARRAY.read_text(encoding="utf-8")
        self.assertNotIn("checkPrimBounds", text,
                         "negative: HsArray reintroduced the flag-gated skip")

    def test_no_silent_arm_in_mallocops(self) -> None:
        # Negative: both limit intercepts must refuse unresolvable
        # carriers loudly instead of returning silently.
        text = MALLOCOPS.read_text(encoding="utf-8")
        self.assertEqual(
            text.count("throw refuseLimitCarrier"), 2,
            "negative: an arming entry lost its fail-closed refusal")

    def test_no_test_name_special_casing(self) -> None:
        for path in (HSARRAY, MALLOCOPS):
            text = code_text(path)
            for needle in ("arr006", "arr010", "allocLimit1", "allocLimit3"):
                self.assertNotIn(needle, text,
                                 f"negative: test-name special-casing in {path.name}")

    def test_empty_copy_refusals_observed(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_check(
            "ghcjvm.rts.ArrayPrimopsHotPathCheck", [])
        self.assertEqual(code, 0, f"negative: hotpath run failed:\n{output}")
        for needle in ("ok hsarray:neg-copy-zero-past-end",
                       "ok hsarray:neg-copy-zero-negative",
                       "ok hsarray:neg-copy-zero-unchecked"):
            self.assertIn(needle, output,
                          f"negative: empty-copy refusal leg missing: {needle}\n{output}")

    def test_garbage_carrier_refusals_observed(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_check(
            "ghcjvm.rts.ArrAllocLimitClusterCheck", [])
        self.assertEqual(code, 0, f"negative: cluster run failed:\n{output}")
        for needle in ("ok regression:enable-long-carrier",
                       "ok regression:enable-null-carrier",
                       "ok regression:enable-no-args",
                       "ok regression:disable-string-carrier",
                       "ok regression:refusals-leave-disarmed",
                       "ok neg:enable-garbage-leaves-disarmed",
                       "ok neg:garbage-leaves-disarmed",
                       "ok neg:null-fiber-set"):
            self.assertIn(needle, output,
                          f"negative: carrier refusal leg missing: {needle}\n{output}")


if __name__ == "__main__":
    unittest.main()
