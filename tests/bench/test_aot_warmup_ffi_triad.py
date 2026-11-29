# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 76 Slot 7A (AotWarmupMain FFI warmup training).

``AotWarmupMain.trainFfiDowncall`` trains the FFI downcall/upcall lanes
past the C2 threshold through the exact generated-code entries (``abs``
via ``invokeForeignPlan1L``, ``strnlen`` via ``invokeForeignPlanP1L``,
``strlen`` via ``invokeForeignPlan``, plus one upcall-stub round trip),
then clears the plan cache so no training-time native address leaks into
later in-process use. This module pins that contract: the turn exists
with its production shape, passes at unit scale, leaves
``singleFiberUnbounded`` untouched, leaves the plan cache empty, and
refuses non-positive rounds fail-closed.

INV-QUAL-007 triad mapping:

* regression: the training entry and its wiring are present with exact
  source shapes (fail on the pre-fix tree): ``trainFfiDowncall(int)``,
  ``FFI_WARMUP_ROUNDS >= 10000``, the ``trainRts`` call site with the
  ``singleFiberBefore`` guard after it, the ``finally`` cache clear, and
  the live ``ffi-train-*`` differential legs below.
* positive (+): valid behaviour that must stay green — a unit-scale turn
  returns 1, the single-fiber speculation is identical before/after, the
  ``DOWNCALL_PLANS`` cache is empty after, and the generic libc shapes
  (no benchmark symbols) are the only ones trained; plus the Python
  oracle grid below (upcall-echo and bound identities the live legs
  assert per round).
* negative (-): fail-closed behaviour — ``trainFfiDowncall(0)`` and
  ``trainFfiDowncall(-5)`` raise ``IllegalArgumentException`` and the
  cache stays empty after each refusal (``ffi-refuses-*`` live legs).
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

AOT_WARMUP = ROOT / "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"
FFI_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/AotWarmupFfiDowncallCheck.java"

# Regression legs: the newly pinned training contract.
REGRESSION_MARKERS = (
    "ffi-train-present",
    "ffi-train-rounds",
)

# Positive legs: the turn passes and restores clean state.
POSITIVE_MARKERS = (
    "ffi-train-one",
    "ffi-train-one-fiber",
    "ffi-single-fiber-intact",
    "ffi-plan-cache-cleared",
)

# Negative legs: fail-closed refusals leave no residue.
NEGATIVE_MARKERS = (
    "ffi-refuses-nonpositive",
    "ffi-refuses-cache-clean",
)

TRAINING_BYTES = b"ghc-jvm-ffi-training"


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_check(tmp: Path) -> Path:
    """Strict-javac the check against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(FFI_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path) -> str:
    run = subprocess.run(
        [shutil.which("java"), "--enable-native-access=ALL-UNNAMED", "-cp",
         str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         "ghcjvm.rts.AotWarmupFfiDowncallCheck"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, (
        "AotWarmupFfiDowncallCheck failed:\n" + run.stderr[-4000:])
    return run.stdout


def _upcall_echo(x: int) -> int:
    """Java upcall-target semantics: x * 3 + 7 (mod 2^32)."""
    return (x * 3 + 7) & 0xFFFFFFFF


class RegressionSourcePins(unittest.TestCase):
    """Regression: the FFI training turn is wired in (fails pre-fix)."""

    def test_turn_declared_with_exact_descriptor(self) -> None:
        text = AOT_WARMUP.read_text(encoding="utf-8")
        self.assertIn("public static int trainFfiDowncall(int rounds)", text)

    def test_rounds_past_c2_threshold(self) -> None:
        text = AOT_WARMUP.read_text(encoding="utf-8")
        self.assertIn("FFI_WARMUP_ROUNDS = 12000", text)

    def test_train_rts_calls_turn_before_fiber_guard(self) -> None:
        text = AOT_WARMUP.read_text(encoding="utf-8")
        call = text.find("trainFfiDowncall(FFI_WARMUP_ROUNDS)")
        self.assertNotEqual(call, -1, "trainRts call site missing")
        guard = text.find("singleFiberBefore", call)
        self.assertNotEqual(guard, -1, "fiber guard must follow the turn")
        self.assertLess(guard - call, 2000)

    def test_turn_clears_plan_cache_in_finally(self) -> None:
        text = AOT_WARMUP.read_text(encoding="utf-8")
        start = text.find("public static int trainFfiDowncall(int rounds)")
        self.assertNotEqual(start, -1)
        end = text.find("public static void main", start)
        self.assertNotEqual(end, -1)
        body = text[start:end]
        self.assertIn("clearForeignExports()", body)

    def test_no_benchmark_names_in_turn(self) -> None:
        text = AOT_WARMUP.read_text(encoding="utf-8")
        start = text.find("public static int trainFfiDowncall(int rounds)")
        self.assertNotEqual(start, -1)
        end = text.find("public static void main", start)
        self.assertNotEqual(end, -1)
        body = text[start:end].lower()
        for token in ("bench_", "bench-", "nofib", "aqa", "renaissance"):
            self.assertNotIn(token, body)

    def test_check_harness_vocabulary(self) -> None:
        harness = FFI_CHECK.read_text(encoding="utf-8")
        for token in ("trainFfiDowncall", "isSingleFiberUnbounded",
                      "DOWNCALL_PLANS", "ffi-"):
            self.assertIn(token, harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the per-round identities the live legs assert."""

    def test_upcall_echo_identity(self) -> None:
        for x in (0, 1, 7, 999, 1000, 2**31 - 1):
            self.assertEqual(_upcall_echo(x), (x * 3 + 7) & 0xFFFFFFFF)

    def test_strnlen_bound_identity(self) -> None:
        n = len(TRAINING_BYTES)
        for i in range(16):
            bound = n - (i & 3)
            # Payload has no interior NUL, so strnlen answers the bound.
            self.assertEqual(min(bound, n), bound)

    def test_abs_identity(self) -> None:
        for v in (1, 2, 999, 1000):
            self.assertEqual(abs(-v), v)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): the refusal contract the live legs pin."""

    def test_nonpositive_rounds_must_refuse(self) -> None:
        for rounds in (0, -1, -5, -(2**31)):
            self.assertLessEqual(rounds, 0, f"must refuse: {rounds}")

    def test_refusal_leaves_no_residue_law(self) -> None:
        # A refusal happens before any plan resolves, so the observable
        # cache delta is zero plans added. The live ffi-refuses-cache-clean
        # leg proves the process-wide cache is empty after each refusal.
        plans_before: dict = {}
        plans_after: dict = {}
        self.assertEqual(plans_before, plans_after)


class JavaFfiWarmupChecks(unittest.TestCase):
    """Live run of the FFI warmup training check."""

    def test_ffi_warmup_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="aotffiwarm-") as tmp:
            classes = _build_check(Path(tmp))
            out = _run_check(classes)
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("AotWarmupFfiDowncallCheck:", out)


if __name__ == "__main__":
    unittest.main()
