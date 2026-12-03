#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 lane ``perf(scheduler-ring-opt)``.

Slice under test (strict disjoint ownership — only
``jvm/rts/src/ghcjvm/rts/{Scheduler,Dispatcher,Fiber}.java`` change, and
only ``Scheduler.java`` does here):

* ``readyLocked`` — the lock-held half of ``Scheduler.ready`` used by the
  fused YIELD epilogues (``runFastDispatch``, ``runFastDispatchBatch``,
  ``finishFastDispatchSlow``) and the lock-held throwTo/idle legs, instead
  of a reentrant ``RtsLock`` acquisition (See Note [Fused Yield Requeue]).
* Wake-gate ground truth — ``postHandoffWakeLocked`` /
  ``tryDirectWakeLocked`` test the exact ``inbox.isEmpty()`` read instead
  of the ``inboxPending`` hint (See Note [Wake-Gate Ground Truth]).  Every
  inbox insertion runs through ``Capability.PendingInbox`` (every mutating
  add raises the hint), so an empty deque is always bypass-safe and a
  non-empty deque always takes the message fallback: strict per-fiber FIFO
  is decided by ground truth, never by the hint.
* Cheapest-first ``stepCapabilityBatch`` gate — structural legs short
  circuit before the two synchronized property-table probes.

All three are 100% general-purpose (INV-QUAL-006: zero benchmark, symbol,
or workload names on these paths) with timer, async-delivery,
throwTo-edge, and capability-affinity legs untouched (INV-RTS-001/002/004).

Regression (fails before the slice, verified by stashing ``Scheduler.java``
and rebuilding): ``SchedRingOptP0Check`` fails on the pre-fix tree with
``ready-locked-present`` / ``budget-present-ready-locked`` (no such
method), ``stale-hint-ready`` (waiter stays BLOCKED), and
``stale-hint-quiet`` (allocating inbox fallback queued); it passes after.
The triad pins the slice markers and the verdict-identical gate shapes so a
revert fails here first.

C2-budget role: there is no ``C2FreqInlineAuditCheck`` in the tree; the
equivalent audit for the touched dispatch methods is
``Slot2MVarDispatchTrimCheck`` (``runFastDispatchBatch`` <= 300B,
``tryChainNextLocked`` / handoff / step / drain / poll <= 325B), run in
every mode alongside ``SchedRingOptP0Check``'s own budget legs
(``readyLocked``, both wake gates, ``stepCapabilityBatch``,
``runFastDispatchBatch``, ``ready``, ``saveAndUnmount``).

``CatchUnwindP0Check`` status: the ``wide-ofn`` / ``wide-direct`` /
``narrow-inline`` legs fail identically with and without this slice on this
host (allocation-metric thresholds in untouched ``CatchFrame`` code;
verified by rebuilding with a pristine ``Scheduler.java``), so the triad
runs the deterministic ``neg`` leg green and confines the full-``all``
output to that pre-existing set instead of asserting it green.
"""

from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
RT_JAR = REPO / ".build/jvm/rts"
RT_TEST = REPO / ".build/jvm/rts-test"
SCHED = REPO / "jvm/rts/src/ghcjvm/rts/Scheduler.java"
CHECK_SRC = REPO / "jvm/rts/test/ghcjvm/rts/SchedRingOptP0Check.java"

MODES: tuple[tuple[str, list[str]], ...] = (
    ("default", []),
    ("fast", ["-Dghcjvm.fastRuntime=true", "-Dghcjvm.allowUserFfi=true"]),
    ("xint-counters-ffi", ["-Xint", "-Dghcjvm.allowUserFfi=true",
                            "-Dghcjvm.rts.counters=true"]),
)

JAVA = [os.path.join(os.environ.get("JAVA_HOME", "/usr"), "bin", "java")]
CHECKS: tuple[tuple[str, str], ...] = (
    ("ghcjvm.rts.SchedRingOptP0Check", "sched-ring-opt-cases ok"),
    ("ghcjvm.rts.SchedFiberHotPathOptCheck", "sched-fiber-opt-cases ok"),
    ("ghcjvm.rts.MVarCasOptP0Check", "mvar-cas-opt-p0-cases ok"),
    ("ghcjvm.rts.Slot2MVarDispatchTrimCheck", "slot2-mvar-dispatch-trim-cases ok"),
    ("ghcjvm.rts.P2MVarThreadRingCheck", "p2-mvar-thread-ring-cases ok"),
)


def _ensure_built() -> None:
    for jar in (RT_JAR, RT_TEST):
        if not jar.is_dir():
            raise AssertionError(f"missing build output {jar}; run make first")
    if not (RT_JAR / "ghcjvm/rts/Scheduler.class").exists():
        raise AssertionError("Scheduler.class missing; run make first")


def _java_run(cls: str, flags: list[str],
              args: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        JAVA + ["-Xmx384m", "-Xverify:all", *flags,
                "-cp", f"{RT_JAR}:{RT_TEST}", cls, *(args or [])],
        cwd=str(REPO), capture_output=True, text=True, check=False,
        timeout=300,
    )


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _method_body(src: str, sig: str) -> str:
    """Extract the brace-matched body of the method starting at ``sig``."""
    i = src.index(sig)
    open_idx = src.index("{", i)
    depth = 0
    for j in range(open_idx, len(src)):
        if src[j] == "{":
            depth += 1
        elif src[j] == "}":
            depth -= 1
            if depth == 0:
                return src[open_idx:j]
    raise AssertionError(f"unbalanced braces for {sig}")


def _baseline_count(path: Path) -> int | None:
    try:
        st = subprocess.run(
            ["git", "show", f"HEAD:{path.relative_to(REPO).as_posix()}"],
            cwd=str(REPO), capture_output=True, text=True, check=False,
            timeout=60,
        )
    except OSError:
        return None
    if st.returncode != 0:
        return None
    return st.stdout.count("System.getProperty")


class SchedulerRingOptTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_built()

    # ---------------------------------------------------------- regression

    def test_slice_markers_present(self):
        src = _read(SCHED)
        for marker in ("Note [Fused Yield Requeue]",
                       "Note [Wake-Gate Ground Truth]",
                       "See Note [Fused Yield Requeue]",
                       "See Note [Wake-Gate Ground Truth]",
                       "private boolean readyLocked(Fiber f)"):
            with self.subTest(marker=marker):
                self.assertIn(marker, src, f"missing slice marker {marker}")

    def test_ready_locked_call_sites(self):
        src = _read(SCHED)
        # Definition + fused epilogues + throwTo/idle lock-held legs.
        self.assertGreaterEqual(src.count("readyLocked("), 8,
                                "readyLocked call sites regressed")

    def test_wake_gates_use_ground_truth(self):
        src = _read(SCHED)
        for sig in ("void postHandoffWakeLocked(Fiber fiber, Object token)",
                    "boolean tryDirectWakeLocked(Fiber fiber, Object token, Blocker blocker)"):
            with self.subTest(gate=sig):
                body = _method_body(src, sig)
                self.assertIn("c.inbox.isEmpty()", body,
                              f"{sig} lost the exact emptiness read")
                self.assertNotIn("!c.inboxPending", body,
                                 f"{sig} reintroduced the stale hint leg")

    def test_retained_drain_hints_untouched(self):
        # The hint stays the cheap pre-check everywhere a drain may be
        # skipped (fused epilogues, chaining, step gates): acting on a stale
        # read there would strand a message.
        src = _read(SCHED)
        for sig in ("boolean runFastDispatch(",
                    "int runFastDispatchBatch(",
                    "Fiber tryBeginFastDispatch("):
            with self.subTest(site=sig):
                self.assertIn("inboxPending", _method_body(src, sig),
                              f"{sig} lost its drain-skip hint")

    # ---------------------------------------------------------- positive

    def test_checks_green_all_modes(self):
        for mode, flags in MODES:
            for cls, tally in CHECKS:
                with self.subTest(check=cls, mode=mode):
                    st = _java_run(cls, flags)
                    self.assertEqual(st.returncode, 0,
                                     f"{cls}@{mode} rc={st.returncode}\n{st.stdout[-2000:]}\n{st.stderr[-2000:]}")  # noqa: E501
                    self.assertIn(tally, st.stdout, f"{cls}@{mode} tally")

    def test_catch_unwind_neg_all_modes(self):
        for mode, flags in MODES:
            with self.subTest(mode=mode):
                st = _java_run("ghcjvm.rts.CatchUnwindP0Check", flags, ["neg"])
                self.assertEqual(st.returncode, 0,
                                 f"catch-neg@{mode}\n{st.stdout[-2000:]}")
                self.assertIn("failures 0", st.stdout)

    def test_catch_unwind_all_confined_to_preexisting(self):
        # Full `all` fails on this host with and without the slice
        # (allocation-metric legs in untouched CatchFrame code). Confine:
        # every FAIL line must belong to that pre-existing set and none may
        # touch this lane's surface.
        st = _java_run("ghcjvm.rts.CatchUnwindP0Check", [])
        out = st.stdout + st.stderr
        fails = [ln for ln in out.splitlines() if ln.startswith("FAIL ")]
        if not fails and st.returncode == 0:
            return  # Host where the metric legs pass: vacuously fine.
        self.assertTrue(fails, f"catch-all rc={st.returncode} without FAIL lines")
        lane_words = ("sched", "ready", "wake", "handoff", "yield", "chain",
                      "runq", "inbox", "dispatch", "MVar", "mvar", "throwto")
        for ln in fails:
            with self.subTest(line=ln[:60]):
                low = ln.lower()
                self.assertFalse(any(w in low for w in lane_words),
                                 f"new failure on this lane's surface: {ln}")
                self.assertTrue(
                    low.startswith("wide-ofn-") or "wide-direct" in low
                    or "narrow" in low or "pap" in low or "stable" in low
                    or "materialized" in low or "reuse" in low or "one " in low,
                    f"failure outside the pre-existing set: {ln}")

    # ---------------------------------------------------------- negative

    def test_no_new_runtime_flags(self):
        st = subprocess.run(
            ["git", "status", "--short", "--",
             "docs/reports/flag-sprawl-registry.json"],
            cwd=str(REPO), capture_output=True, text=True,
            check=True, timeout=60,
        )
        self.assertEqual(st.stdout.strip(), "",
                         "flag-sprawl-registry.json must be untouched")
        st = subprocess.run(
            ["git", "diff", "--unified=0", "--",
             "jvm/rts/src/ghcjvm/rts/Scheduler.java",
             "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
             "jvm/rts/src/ghcjvm/rts/Fiber.java"],
            cwd=str(REPO), capture_output=True, text=True,
            check=True, timeout=60,
        )
        added = [ln for ln in st.stdout.splitlines() if ln.startswith("+")
                 and not ln.startswith("+++")]
        for ln in added:
            with self.subTest(line=ln[:80]):
                self.assertNotIn("System.getProperty", ln)
                self.assertNotIn("System.getenv", ln)
                self.assertNotIn("-Dghcjvm", ln)
        for path in (REPO / "jvm/rts/src/ghcjvm/rts/Scheduler.java",
                     REPO / "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
                     REPO / "jvm/rts/src/ghcjvm/rts/Fiber.java"):
            with self.subTest(path=path.name):
                base = _baseline_count(path)
                if base is None:
                    self.skipTest("no HEAD bytes available; count skipped")
                self.assertEqual(_read(path).count("System.getProperty"), base,
                                 f"{path.name}: no new property reads")

    def test_new_check_source_triad_shape(self):
        src = _read(CHECK_SRC)
        for marker in ("SchedRingOptP0Check", "sched-ring-opt-cases ok",
                       "stale-hint", "readyLocked", "YieldPostCode",
                       "multicap-fallback", "stale-noop"):
            with self.subTest(marker=marker):
                self.assertIn(marker, src, f"check lost {marker}")


if __name__ == "__main__":
    if "--built" not in sys.argv:
        _ensure_built()
    unittest.main()
