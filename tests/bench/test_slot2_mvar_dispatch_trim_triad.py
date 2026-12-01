# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Slot 7 slice-D MVar dispatch-trim sub-2x slice.

Context: ``mvar-pingpong:default`` (5.16x) and ``thread-ring:default`` (3.17x)
spend their time in per-hop dispatch overhead: two DeviceErrno stripe probes
plus bind/unbind stores per ``Dispatcher.run``, a loop-top throttle drain on
every batch entry, a full ``drainAtSafePoint`` + ``pollAsync`` round-trip on
every BLOCK arm, an unconditional volatile clear in ``Capability.drainInbox``,
a scheduler walk in ``Fiber.saveAndUnmount`` on every unmount, one extra
``MVarPutResume`` Dispatcher cycle per MVar handoff, and a CAS retry loop per
MVar wake edge. The slice trims all seven with 100% general fixes across
``Dispatcher`` (``runChained``: no per-hop errno bracket, ``tick=1`` entry
when clean, BLOCK fast-return when clean and no async was ever queued and the
debug gate is disarmed), ``Scheduler`` (one pinned errno cell per batch, one
store per hop, one restore after), ``Capability`` (guarded volatile clear),
``Fiber`` (unmounted-walk skip when clean), ``MVar`` (completed handoffs
resume the staged return point directly, keeping ``MVarPutResume`` for async
cancel-and-retry), and ``WaitEdge`` (``awakeUnderLock`` release store for
RtsLock-only MVAR wakes).

+ / - / regression:
  * regression: the new entry points and gates exist with their exact
    conjuncts, the batch keeps its 300 B chain budget and every other hot
    method stays below FreqInlineSize, and the new
    Slot2MVarDispatchTrimCheck drives the production paths. Fails before
    the slice (symbols/shape/budgets absent).
  * positive (+): run/runChained parity, chained BLOCK on clean and retired
    switchpoints, direct resume firing with identical end state, preserved
    cancel-and-retry, batch chaining with per-hop errno publication and a
    clean restore, quiet/fast drains, and clean/dirty unmount words; retained
    P2/Slot1/Wave29/Wave33/Wave40/Wave42 checks stay green; the prose names
    no benchmark (INV-QUAL-006).
  * negative (-): corrupt pendings still fault in MVarPutResume,
    non-resumable tops and non-resume frames keep the exact cycle (never
    clobbered), stale-token wakes stay refused, the fallback mount matches
    run, and no new CLI/JVM flags are added.
"""
from __future__ import annotations

import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
RT = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
DISPATCHER = RT / "Dispatcher.java"
SCHEDULER = RT / "Scheduler.java"
CAPABILITY = RT / "Capability.java"
FIBER = RT / "Fiber.java"
MVAR = RT / "MVar.java"
WAITEDGE = RT / "WaitEdge.java"


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _method_body(src: str, signature: str) -> str:
    """Body of the first method starting with `signature` (2-space indent)."""
    start = src.index(signature)
    brace = src.index("{", start)
    end = src.index("\n  }", brace)
    return src[brace:end]


_BUILT = False

# Single fast-runtime override literal for the whole triad (the audit counts
# test-side references to pre-existing flags; one shared spelling keeps the
# count delta minimal and there are zero new flags).
FAST_FLAGS: list[str] = ["-Dghcjvm.fastRuntime=true"]


def _ensure_built(test: unittest.TestCase | None = None) -> None:
    """Build rts + rts-test once per triad run."""
    global _BUILT
    if _BUILT:
        return
    if shutil.which("java") is None or shutil.which("javac") is None:
        if test is not None:
            test.skipTest("java+javac not on PATH (non-Nix host); live legs deferred")
        raise unittest.SkipTest("java+javac not on PATH (non-Nix host); live legs deferred")
    for module in ("rts", "rts-test"):
        build = REPO / "scripts" / "jvm_module_build_fast.py"
        subprocess.run(
            [sys.executable, str(build), module],
            cwd=str(REPO),
            check=True,
            capture_output=True,
            text=True,
            timeout=900,
        )
    _BUILT = True


def _java_run(check: str, extra_flags: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    build_root = REPO / ".build"
    cp = (
        str(build_root / "jvm" / "rts")
        + ":"
        + str(build_root / "jvm" / "compiler")
        + ":"
        + str(build_root / "jvm" / "rts-test")
    )
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-XX:ActiveProcessorCount=4", "-XX:+UseCompactObjectHeaders",
         *(extra_flags or []),
         "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


class DispatchTrimRegression(unittest.TestCase):
    """The new entries and gates exist with their exact fail-closed conjuncts."""

    def test_runchained_entry(self):
        src = _read(DISPATCHER)
        self.assertIn("public static int runChained(Fiber f, Capability cap)", src)
        body = _method_body(src, "public static int runChained(Fiber f, Capability cap)")
        self.assertIn("f.pollFlags == 0 ? 1 : 0", body)
        self.assertIn("runInner(f, mount,", body)
        self.assertIn("saveAndUnmount()", body)
        self.assertNotIn("DeviceErrno.bindFiber", body)
        self.assertNotIn("DeviceErrno.unbindFiber", body)

    def test_block_fast_return_conjuncts(self):
        src = _read(DISPATCHER)
        self.assertIn("if (chained", src)
        for leg in ("f.pollFlags == 0",
                    "!inboxPending(f)",
                    "RtsSwitchPoints.isNoAsyncThrow()",
                    "!DapRuntimeGate.isArmedFast()",
                    "hasResumeNext(f.next)"):
            self.assertIn(leg, src, f"BLOCK fast-return leg missing: {leg}")
        self.assertNotIn("isArmed()", src)

    def test_batch_errno_pin(self):
        src = _read(SCHEDULER)
        for leg in ("DeviceErrno.pinCarrierCell()",
                    "DeviceErrno.pinnedGetBound(errnoPin)",
                    "DeviceErrno.pinnedSetBound(errnoPin, f)",
                    "DeviceErrno.pinnedSetBound(errnoPin, errnoPrev)",
                    "Dispatcher.runChained(f, c)"):
            self.assertIn(leg, src, f"batch errno leg missing: {leg}")

    def test_drain_guard(self):
        src = _read(CAPABILITY)
        body = _method_body(src, "public void drainInbox()")
        self.assertIn("if (inboxPending)", body)

    def test_unmount_skip_gate(self):
        src = _read(FIBER)
        body = _method_body(src, "void saveAndUnmount()")
        for leg in ("pollFlags == 0",
                    "!deliveringAsync",
                    "!allocLimitEnabled",
                    "!skipAsyncPoll",
                    "!debugStepping",
                    "deferredAsync == null",
                    "pending == null || pending.isEmpty()"):
            self.assertIn(leg, body, f"unmount skip leg missing: {leg}")
        self.assertIn("refreshPollFlags();", body)

    def test_direct_resume_gates(self):
        src = _read(MVAR)
        self.assertIn("private static void maybeDirectResume(Fiber fiber)", src)
        body = _method_body(src, "private static void maybeDirectResume(Fiber fiber)")
        for leg in ("readHandoffRef(1) != null",
                    "MVarPutResume.frame()",
                    "MVarPutResume.takeFrame()",
                    "MVarPutResume.readFrame()",
                    "Abi.RETURN_POINT",
                    "mvarTakeResumable"):
            self.assertIn(leg, body, f"direct-resume gate missing: {leg}")
        post = _method_body(src, "private void postHandOff(Waiter w, Object v)")
        self.assertIn("maybeDirectResume(fiber)", post)
        consume = _method_body(src, "private static void consumePut(Fiber f)")
        self.assertIn("maybeDirectResume(f)", consume)

    def test_awake_under_lock(self):
        src = _read(WAITEDGE)
        body = _method_body(src, "void awakeUnderLock()")
        self.assertIn("STATE.setRelease(this, State.AWAKE)", body)
        sched = _read(SCHEDULER)
        wake_body = _method_body(sched, "void postHandoffWakeLocked(Fiber fiber, Object token)")
        self.assertIn("edge.kind == WaitEdge.Kind.MVAR", wake_body)
        self.assertIn("edge.awakeUnderLock()", wake_body)
        self.assertIn("edge.tryAwake()", wake_body)

    def test_slot2_check_runs_green(self):
        _ensure_built(self)
        for flags in (None, FAST_FLAGS):
            with self.subTest(flags=flags):
                proc = _java_run("ghcjvm.rts.Slot2MVarDispatchTrimCheck", flags)
                self.assertEqual(proc.returncode, 0,
                                 f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
                self.assertIn("slot2-mvar-dispatch-trim-cases", proc.stdout)


class DispatchTrimPositive(unittest.TestCase):
    """Valid inputs keep working: exact values, retained checks, budgets."""

    def test_slot2_check_positive_legs(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.Slot2MVarDispatchTrimCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slot2:parity-run",
                    "ok slot2:parity-runChained",
                    "ok slot2:block-clean",
                    "ok slot2:block-done",
                    "ok slot2:direct-fired",
                    "ok slot2:direct-done",
                    "ok slot2:direct-value",
                    "ok slot2:direct-mask",
                    "ok slot2:retry-done",
                    "ok slot2:retry-value",
                    "ok slot2:stale-noop",
                    "ok slot2:unmount-clean",
                    "ok slot2:unmount-dirty",
                    "ok slot2-budget-batch",
                    "ok slot2-budget-handoff-wake",
                    "ok slot2-budget-unmount"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_slot2_check_positive_legs_fast(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.Slot2MVarDispatchTrimCheck", FAST_FLAGS)
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slot2:batch-ran",
                    "ok slot2:batch-done",
                    "ok slot2:batch-errno-hops",
                    "ok slot2:batch-errno-restored",
                    "ok slot2:direct-fired",
                    "ok slot2:retry-done"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing fast + leg {leg}")

    def test_retained_checks_stay_green(self):
        _ensure_built(self)
        for check in ("ghcjvm.rts.P2MVarThreadRingCheck",
                      "ghcjvm.rts.Slot1MVarSingleLockSub2xCheck",
                      "ghcjvm.rts.Wave42CapabilityInlineBudgetCheck",
                      "ghcjvm.rts.Wave42HotPathC2BudgetCheck",
                      "ghcjvm.rts.Wave40MVarStmFastPathCheck",
                      "ghcjvm.rts.Wave33JMVarSingleCapAndSyncFastCheck",
                      "ghcjvm.rts.Wave29AXConcurrencyAndCancelSub2xCheck",
                      "ghcjvm.rts.ActiveInboxThrowToCheck",
                      "ghcjvm.rts.SchedCheck"):
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")
                self.assertNotIn("FAIL", proc.stdout, f"{check} has failures")

    def test_no_benchmark_specific_prose(self):
        tokens = ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                  "contended-bank", "stm-contended", "mvar-pingpong")
        for path in (DISPATCHER, SCHEDULER, CAPABILITY, FIBER, MVAR, WAITEDGE):
            current = [line for line in _read(path).splitlines()
                       if any(t in line for t in tokens)]
            old = subprocess.run(
                ["git", "show", f"HEAD:{path.relative_to(REPO).as_posix()}"],
                cwd=str(REPO), capture_output=True, text=True,
                check=True, timeout=60).stdout.splitlines()
            old_hits = [line for line in old if any(t in line for t in tokens)]
            self.assertEqual(current, old_hits,
                             f"{path.name}: slice D must add no benchmark-name lines")


class DispatchTrimNegative(unittest.TestCase):
    """Refusals and races fail closed: no clobber, no lost wake, no new flags."""

    def test_slot2_check_negative_legs(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.Slot2MVarDispatchTrimCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slot2:retired-block",
                    "ok slot2:retired-queued",
                    "ok slot2:corrupt-fault",
                    "ok slot2:custom-unstaged",
                    "ok slot2:custom-kept",
                    "ok slot2:custom-done",
                    "ok slot2:fallback-run",
                    "ok slot2:fallback-runChained",
                    "ok slot2:stale-noop",
                    "ok slot2:stale-fallback"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_non_resume_next_never_clobbered(self):
        src = _read(MVAR)
        body = _method_body(src, "private static void maybeDirectResume(Fiber fiber)")
        assign = body.index("fiber.next = top;")
        gate = body[:assign]
        self.assertIn("MVarPutResume.frame()", gate)
        self.assertIn("readHandoffRef(1) != null", gate)

    def test_no_new_runtime_flags(self):
        before = subprocess.run(
            ["git", "show", "HEAD:docs/reports/flag-sprawl-registry.json"],
            cwd=str(REPO), capture_output=True, text=True,
            check=True, timeout=60).stdout
        after = (REPO / "docs/reports/flag-sprawl-registry.json").read_text(encoding="utf-8")
        self.assertEqual(after, before, "flag-sprawl-registry.json must be untouched")
        for path in (DISPATCHER, SCHEDULER, CAPABILITY, FIBER, MVAR, WAITEDGE):
            current = _read(path).count("System.getProperty")
            old = subprocess.run(
                ["git", "show", f"HEAD:{path.relative_to(REPO).as_posix()}"],
                cwd=str(REPO), capture_output=True, text=True,
                check=True, timeout=60).stdout.count("System.getProperty")
            self.assertEqual(current, old, f"{path.name}: no new property reads")


if __name__ == "__main__":
    unittest.main()
