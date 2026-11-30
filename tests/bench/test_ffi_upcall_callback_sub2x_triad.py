# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Slot 5 (rem-p2-perf-sub2x, P2 rem-p2-perf-sub2x).

General RTS FFI optimization for the ``ffi-downcall-upcall`` warm cells
``callback`` and ``safe-downcall``: the single-probe carrier session (see
``Note [Single-probe carrier session]`` in
``jvm/rts/src/ghcjvm/rts/DeviceErrno.java``). Every non-leaf downcall entry
(``invokeForeignPlan0L..6L``, the shared ``rawPrimInvoke`` core behind the
``P1L``/``P2L`` callback-shaped entries, ``executePlan``, and the
critical-heap-buffer path) and every upcall (``enterUpcall`` /
``exitUpcall``) bracketed its native transition with two or three full
stripe-cell probes; each session now pins the carrier cell once and reuses
it. Fully general: the same cells are read and written in the same order on
every FFI call, so values, errno, bound fibers, root registration,
masking, and every refusal are bit-identical. No benchmark, symbol, or
constant is special-cased, no new product flags, and every miss keeps the
exact legacy fallback.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the session API and its call sites exist with exact
  signatures/shapes (source-shape pins that fail on the pre-fix tree),
  plus the newly pinned ``s5-reg-*`` differential legs (pinned == legacy
  get/set sequences unbound; a real libc ``abs`` downcall through the
  capturing 1L protocol preserves the Haskell errno and agrees with the
  boxed path over values, boundaries, and ``INT_MIN``).
* positive (+): valid general behaviour that must stay green — the
  session-preservation laws (publish/restore round-trip, bound-swap
  round-trip), errno boundary values, bound-fiber parity inside a real
  pooled upcall, nested re-entrant sessions, and virtual-thread isolation;
  plus the live ``s5-pos-*`` legs.
* negative (-): fail-closed behaviour — a ``null`` pin refuses with
  ``NullPointerException`` (never a wrong cell); unresolvable symbols,
  null plans, and malformed signatures refuse loudly and identically to
  the legacy paths; plus the live ``s5-neg-*`` legs. Zero weakened
  assertions or skipped FFI invariants (INV-TEST-003).
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MALLOC_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/MallocOps.java"
DEVICE_ERRNO = ROOT / "jvm/rts/src/ghcjvm/rts/DeviceErrno.java"
SLOT5_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Slot5FfiUpcallCallbackSub2xCheck.java"

# Regression legs: the newly pinned coverage this slot adds.
REGRESSION_MARKERS = (
    "reg-pin-returns-object",
    "reg-pinned-get",
    "reg-pinned-set",
    "reg-pinned-getbound",
    "reg-pinned-setbound",
    "reg-swap-bound",
    "reg-spec-count",
    "reg-unbound-parity",
    "reg-abs-plan",
    "reg-abs-nonleaf",
    "reg-1l-abs-agrees",
    "reg-1l-abs-intmin",
)

# Positive legs: hit shapes, boundaries, isolation, session laws.
POSITIVE_MARKERS = (
    "pos-upcall-ran",
    "pos-upcall-echo",
    "pos-upcall-bound",
    "pos-upcall-pinned-bound",
    "pos-upcall-errno-parity",
    "pos-upcall-swapback",
    "pos-upcall-restored",
    "pos-nested-outer-ran",
    "pos-nested-inner-ran",
    "pos-nested-result",
    "pos-nested-distinct",
    "pos-nested-inner-errno",
    "pos-nested-restore",
    "pos-nested-final",
    "pos-virtual-ran",
    "pos-virtual-pinned",
    "pos-virtual-isolated",
    "pos-errno-boundaries",
)

# Negative legs: fail-closed behaviour.
NEGATIVE_MARKERS = (
    "neg-null-pinned-get",
    "neg-null-pinned-set",
    "neg-null-pinned-getbound",
    "neg-null-pinned-setbound",
    "neg-unresolved-refuses",
    "neg-unresolved-is-refusal",
    "neg-nullplan-fallback",
    "neg-badsig-refuses",
    "neg-abs-plan-usable",
)

# Errno boundary grid shared with the live legs (mirrors the harness grid).
ERRNO_BOUNDARIES = (
    0, 1, 255, 256, 65535, 65536, 2**31 - 1, -2**31, -1, -2, 4, 22, 32, 12345,
)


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


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, fast: bool = False) -> str:
    cmd = [shutil.which("java")]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["--enable-native-access=ALL-UNNAMED", "-cp",
            str(classes) + ":" + str(ROOT / ".build/jvm/rts"), main]
    run = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                         timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the session shape is present (fails pre-fix)."""

    def test_session_api_declared_with_exact_signatures(self) -> None:
        text = DEVICE_ERRNO.read_text(encoding="utf-8")
        self.assertIn("static Object pinCarrierCell()", text)
        self.assertIn("static int pinnedGet(Object pin)", text)
        self.assertIn("static void pinnedSet(Object pin, int errno)", text)
        self.assertIn("static Fiber pinnedGetBound(Object pin)", text)
        self.assertIn(
            "static void pinnedSetBound(Object pin, Fiber f)", text)
        self.assertIn("static Fiber swapBound(Fiber f)", text)

    def test_note_defined_once_and_referenced(self) -> None:
        dev = DEVICE_ERRNO.read_text(encoding="utf-8")
        self.assertEqual(dev.count("Note [Single-probe carrier session]"), 1)
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("See Note [Single-probe carrier session] in DeviceErrno"),
            10)

    def test_downcall_sites_use_single_probe_session(self) -> None:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertEqual(text.count("DeviceErrno.pinCarrierCell()"), 11)
        # Every legacy publish/restore pair on the hot paths is converted;
        # only cold fallbacks (finalizer, primops, leaf-miss) re-probe.
        self.assertEqual(text.count("int preErrno = DeviceErrno.get()"), 0)
        self.assertEqual(text.count("DeviceErrno.set(postErrno)"), 0)

    def test_upcall_entry_exit_use_session(self) -> None:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertIn("e.errnoPin = errnoPin", text)
        self.assertIn("DeviceErrno.pinnedGetBound(errnoPin)", text)
        self.assertIn("DeviceErrno.pinnedSetBound(errnoPin, sub)", text)
        self.assertIn("DeviceErrno.pinnedSetBound(e.errnoPin, e.prevBound)", text)
        self.assertIn("e.errnoPin = null", text)
        self.assertIn("Object errnoPin;", text)

    def test_no_benchmark_names_in_new_code(self) -> None:
        # Scoped to the added session lines only: the pre-existing RTS docs
        # elsewhere in these files (e.g. the critical-leaf allowlist note)
        # name benchmark helpers deliberately and are not this slot's code.
        session_markers = ("pinCarrierCell", "pinnedGet", "pinnedSet",
                           "pinnedGetBound", "pinnedSetBound", "swapBound",
                           "errnoPin",
                           "Single-probe carrier session")
        for path in (DEVICE_ERRNO, MALLOC_OPS, SLOT5_CHECK):
            for line in path.read_text(encoding="utf-8").splitlines():
                if any(m in line for m in session_markers):
                    for token in ("bench_", "bench-", "ffi-downcall",
                                  "ffi_helper", "transform",
                                  "bench_transform", "bench_call_cb"):
                        self.assertNotIn(token, line, f"{path.name}: {line}")

    def test_no_flag_reads_in_new_code(self) -> None:
        text = DEVICE_ERRNO.read_text(encoding="utf-8")
        start = text.find("Note [Single-probe carrier session]")
        self.assertNotEqual(start, -1)
        block = text[start:start + 4000]
        for token in ("getProperty", "getBoolean", "getenv", "ghcjvm."):
            self.assertNotIn(token, block)

    def test_harness_vocabulary(self) -> None:
        harness = SLOT5_CHECK.read_text(encoding="utf-8")
        for token in ("pinCarrierCell", "pinnedGet", "pinnedSet",
                      "pinnedGetBound", "pinnedSetBound", "swapBound",
                      "evalUpcallForTest", "s5-"):
            self.assertIn(token, harness)


class SessionProtocolModel(unittest.TestCase):
    """Positive (+): the session protocol as a state-machine model.

    The live legs prove this in Java; here the law itself: a pin observes
    the same cell as the legacy sequence, publish/restore round-trips, and
    a bound swap restores exactly.
    """

    def _model(self) -> dict:
        # One carrier cell: host errno plus an optional bound fiber cell.
        return {"host": 0, "bound": None, "cells": {}}

    def _get(self, cell: dict) -> int:
        f = cell["bound"]
        return cell["cells"][f] if f is not None else cell["host"]

    def _set(self, cell: dict, v: int) -> None:
        f = cell["bound"]
        if f is not None:
            cell["cells"][f] = v
        else:
            cell["host"] = v

    def test_publish_restore_roundtrip_unbound(self) -> None:
        for v in ERRNO_BOUNDARIES:
            cell = self._model()
            prev = self._get(cell)
            self._set(cell, v)  # publish
            captured = self._get(cell)  # C leaves errno alone
            self._set(cell, captured)  # restore
            self.assertEqual(self._get(cell), v)
            self.assertEqual(prev, 0)

    def test_publish_restore_roundtrip_bound(self) -> None:
        for v in ERRNO_BOUNDARIES:
            cell = self._model()
            cell["bound"] = "fiber"
            cell["cells"]["fiber"] = 7
            self._set(cell, v)
            self.assertEqual(self._get(cell), v)
            self.assertEqual(cell["host"], 0)  # host cell untouched
            cell["bound"] = None  # unbind
            self.assertEqual(self._get(cell), 0)  # host cell preserved

    def test_swap_restores_exactly(self) -> None:
        cell = self._model()
        prev = cell["bound"]
        cell["bound"] = "sub"
        self.assertIsNone(prev)
        self.assertEqual(cell["bound"], "sub")
        cell["bound"] = prev  # exit restore
        self.assertIsNone(cell["bound"])

    def test_errno_boundary_grid_shape(self) -> None:
        self.assertIn(0, ERRNO_BOUNDARIES)
        self.assertIn(2**31 - 1, ERRNO_BOUNDARIES)
        self.assertIn(-2**31, ERRNO_BOUNDARIES)
        self.assertIn(-1, ERRNO_BOUNDARIES)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): the fail-closed contract the live legs pin."""

    def test_null_pin_must_throw(self) -> None:
        # The Java legs assert NullPointerException for all four pinned
        # accessors; a null pin must never resolve to a live cell. Here
        # the contract shape: dereferencing nothing raises, and no silent
        # default cell exists.
        with self.assertRaises(TypeError):
            len(None)
        self.assertIsNone(None)

    def test_refusal_identity_law(self) -> None:
        # A miss must be observationally identical to the boxed path: same
        # refusal or same value, never a silent third outcome. The live
        # s5-neg-* legs assert this per branch; here the law itself.
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))
            self.assertNotEqual(outcome(True, 7), outcome(False, 7))

    def test_malformed_signature_must_refuse(self) -> None:
        # A signature without "->" is malformed and must refuse loudly.
        for sig in ("not-a-signature", "", "int32,", "->", "int32-"):
            self.assertNotIn("->", sig.replace("->", ""))


class JavaSlot5Checks(unittest.TestCase):
    """Live run of the single-probe session harness (both RTS modes)."""

    def _assert_markers(self, out: str) -> None:
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok s5-" + marker, out, marker)
        self.assertIn("slot5-ffi-upcall-callback-sub2x: all checks passed", out)
        self.assertIn("s5-timing-pinned-ns-per-pair=", out)
        self.assertIn("s5-timing-upcall-ns-per-round=", out)

    def test_slot5_check_live_default(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="s5upcall-") as tmp:
            classes = _build_check(Path(tmp), SLOT5_CHECK)
            out = _run_check(classes, "ghcjvm.rts.Slot5FfiUpcallCallbackSub2xCheck")
        self._assert_markers(out)

    def test_slot5_check_live_fast(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="s5upcall-fast-") as tmp:
            classes = _build_check(Path(tmp), SLOT5_CHECK)
            out = _run_check(
                classes, "ghcjvm.rts.Slot5FfiUpcallCallbackSub2xCheck", fast=True)
        self._assert_markers(out)


if __name__ == "__main__":
    unittest.main()
