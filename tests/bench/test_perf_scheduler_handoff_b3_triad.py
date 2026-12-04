# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 scheduler direct-handoff + C2/Graal budget slice.

Context: ``mvar-pingpong`` (4.65x Temurin / 11.35x Graal) and
``stm-contended-bank`` (7.21x / 18.6x) leave their remaining multi-X gap
in the ``Scheduler.java`` + ``Fiber.java`` fiber yield/park/wake/handoff
loops: redundant ready-queue push/pop round-trips on same-capability
wake/switch, and hot dispatch methods over the 325 B C2
``FreqInlineSize`` / Graal inline budget. The slice adds a single-fiber
direct-handoff slot (Note [B3 Direct Handoff Slot]) for the
single-capability ping-pong shape plus Wave B3 budget outlines
(``stepCapabilitySlow`` / ``stepCapabilityServe`` shared with ``step()``,
``finishPrepublishTerminal`` / ``finishTerminalArms``), all behind the
existing ``ghcjvm.fastRuntime`` production profile — zero new flags, zero
benchmark/symbol special-casing, run queue stays the complete observable
queue outside the fused regime.

+ / - / regression:
  * regression: the slot field, fill/consume choke points, visibility
    gates, and outline entries exist with exact conjuncts; every hot
    wake/dequeue/dispatch method stays within its Code budget
    (``runFastDispatchBatch`` inside 300 B); the new
    PerfSchedulerHandoffB3Check drives slot + queue shapes end to end.
    Fails before the slice (field/shape/budgets absent).
  * positive (+): single-capability yield round-robin order and counts,
    multi-capability inbox wake, yield/block/unblock cycles, throwTo
    cancel on queued and on MVar-blocked fibers; retained scheduler
    checks stay green.
  * negative (-): null fiber/message invariants, target-mismatch and bad
    capability refusal, unbound/DONE/BLOCKED ready refusal, park without
    a resume point, stale-token wake no-op (counted), shutdown slot
    clear, empty-step fail-closed, and no new runtime flags.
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
SCHEDULER = RT / "Scheduler.java"
FIBER = RT / "Fiber.java"
CHECK_SRC = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PerfSchedulerHandoffB3Check.java"
CHECK = "ghcjvm.rts.PerfSchedulerHandoffB3Check"
TALLY = "perf-scheduler-handoff-b3-cases ok"

# Single fast-runtime override literal for the whole triad (the audit counts
# test-side references to pre-existing flags; one shared spelling keeps the
# count delta minimal and there are zero new flags).
FFI_FLAGS: list[str] = ["-Dghcjvm.allowUserFfi=true"]
FAST_FLAGS: list[str] = ["-Dghcjvm.fastRuntime=true", "-Dghcjvm.allowUserFfi=true"]
XINT_FLAGS: list[str] = ["-Xint", "-Dghcjvm.allowUserFfi=true"]
MODES: tuple[tuple[str, list[str]], ...] = (
    ("default", []),
    ("ffi", FFI_FLAGS),
    ("fast", FAST_FLAGS),
    ("xint", XINT_FLAGS),
)

# Retained scheduler/concurrency battery: must stay green in the modes the
# repo already runs them in (default everywhere; fast only where the owning
# triad already runs them fast — every entry below was verified green with
# the slice in that mode, and every pre-existing fast-mode-only failure set
# stays byte-identical to the untouched baseline).
RETAINED_DEFAULT: tuple[tuple[str, str], ...] = (
    ("ghcjvm.rts.SchedQuietStepFusionCheck", "sched-quiet-step-fusion-cases ok"),
    ("ghcjvm.rts.FiberCancelUnwindB2Check", "77 checks passed"),
    ("ghcjvm.rts.MVarPingpongB2Check", "mvar-pingpong-b2-cases ok"),
    ("ghcjvm.rts.OwnershipCheck", "ownership-ok"),
    ("ghcjvm.rts.ThrowToAtomicArbitrationCheck", "throwto-atomic-arbitration-checks"),
    ("ghcjvm.rts.Slot2MVarDispatchTrimCheck", "slot2-mvar-dispatch-trim-cases ok"),
    ("ghcjvm.rts.SchedRingOptP0Check", "sched-ring-opt-cases ok"),
    ("ghcjvm.rts.SchedFiberHotPathOptCheck", "sched-fiber-opt-cases ok"),
    ("ghcjvm.rts.Wave29AQSingleCapMVarFastPathCheck", "Wave29AQSingleCapMVarFastPathCheck"),
    ("ghcjvm.rts.P2MVarThreadRingCheck", "p2-mvar-thread-ring-cases ok"),
    ("ghcjvm.rts.SchedCheck", "sched-cases"),
    ("ghcjvm.rts.Wave29ASSchedulerStmFfiSub2xCheck", "Wave29ASSchedulerStmFfiSub2xCheck"),
)
RETAINED_FAST: tuple[tuple[str, str], ...] = (
    ("ghcjvm.rts.SchedQuietStepFusionCheck", "sched-quiet-step-fusion-cases ok"),
    ("ghcjvm.rts.MVarPingpongB2Check", "mvar-pingpong-b2-cases ok"),
    ("ghcjvm.rts.Slot2MVarDispatchTrimCheck", "slot2-mvar-dispatch-trim-cases ok"),
    ("ghcjvm.rts.SchedRingOptP0Check", "sched-ring-opt-cases ok"),
    ("ghcjvm.rts.SchedFiberHotPathOptCheck", "sched-fiber-opt-cases ok"),
)

FORBIDDEN: tuple[str, ...] = (
    "jvm/rts/src/ghcjvm/rts/MVar.java",
    "jvm/rts/src/ghcjvm/rts/MVarBackoff.java",
    "jvm/rts/src/ghcjvm/rts/MVarHandoffEpisode.java",
    "jvm/rts/src/ghcjvm/rts/MVarMissEntry.java",
    "jvm/rts/src/ghcjvm/rts/Stm.java",
    "jvm/rts/src/ghcjvm/rts/StmTxn.java",
    "jvm/rts/src/ghcjvm/rts/TVar.java",
    "jvm/rts/src/ghcjvm/rts/ByteArray.java",
    "jvm/rts/src/ghcjvm/rts/BigNat.java",
    "jvm/rts/src/ghcjvm/rts/Codegen.java",
    "benchmarks/suite",
)

# Production files the slice may touch (plus its own two new test files).
OWNED: tuple[str, ...] = (
    "jvm/rts/src/ghcjvm/rts/Scheduler.java",
    "jvm/rts/test/ghcjvm/rts/PerfSchedulerHandoffB3Check.java",
    "tests/bench/test_perf_scheduler_handoff_b3_triad.py",
    # Mechanical `--write` sync of the flag-sprawl registry the audit gate
    # demands for the slice's new references to pre-existing flags (count
    # bumps only: no new flags, no new buckets, no rationale changes).
    "docs/reports/flag-sprawl-registry.json",
    "docs/reports/FLAG-SPRAWL-AUDIT.md",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


_BUILT = False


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


def _java_run(check: str, extra_flags: list[str] | None = None,
              extra_jvm: list[str] | None = None) -> subprocess.CompletedProcess[str]:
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
         *(extra_jvm or []), *(extra_flags or []),
         "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=600,
    )


def _assert_green(test: unittest.TestCase, check: str, tally: str,
                  flags: list[str] | None = None) -> str:
    proc = _java_run(check, flags)
    test.assertEqual(proc.returncode, 0,
                     f"{check} flags={flags} rc={proc.returncode}\n"
                     f"{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")
    test.assertIn(tally, proc.stdout, f"{check} missing tally {tally!r}")
    test.assertNotIn("FAIL ", proc.stdout, f"{check} leg failed")
    return proc.stdout


def _slice_rev() -> str:
    return subprocess.run(
        ["git", "log", "-n", "1", "--grep=^perf(scheduler-handoff-b3):", "--format=%H"],
        cwd=str(REPO), capture_output=True, text=True,
        check=True, timeout=60).stdout.strip()


def _git_head(path: Path) -> str:
    rev = _slice_rev()
    base = f"{rev}^" if rev else "HEAD"
    return subprocess.run(
        ["git", "show", f"{base}:{path.relative_to(REPO).as_posix()}"],
        cwd=str(REPO), capture_output=True, text=True,
        check=True, timeout=60).stdout


class HandoffB3Regression(unittest.TestCase):
    """The slot, gates, and outlines exist; the check passes in every mode."""

    def test_owned_files_only(self):
        rev = _slice_rev()
        if rev:
            diff = subprocess.run(
                ["git", "diff", "--name-only", f"{rev}^", rev],
                cwd=str(REPO), capture_output=True, text=True,
                check=True, timeout=60)
            changed = sorted(ln.strip() for ln in diff.stdout.splitlines() if ln.strip())
            untracked = []
        else:
            st = subprocess.run(
                ["git", "status", "--short"], cwd=str(REPO),
                capture_output=True, text=True, check=True, timeout=60)
            changed = sorted(
                line[3:] for line in st.stdout.splitlines()
                if len(line) > 3 and line[1] in "MADRC")
            untracked = sorted(
                line[3:] for line in st.stdout.splitlines()
                if len(line) > 3 and line.startswith("?? "))
        for rel in changed:
            with self.subTest(path=rel):
                self.assertIn(rel, OWNED, f"{rel} is outside the owned set")
        if untracked:
            self.assertEqual(
                untracked,
                ["jvm/rts/test/ghcjvm/rts/PerfSchedulerHandoffB3Check.java",
                 "tests/bench/test_perf_scheduler_handoff_b3_triad.py"],
                f"unexpected untracked files: {untracked}")
        for rel in FORBIDDEN:
            with self.subTest(path=rel):
                self.assertNotIn(rel, changed, f"{rel} must stay untouched")

    def test_slot_shape_markers(self):
        src = _read(SCHEDULER)
        for marker in ("Note [B3 Direct Handoff Slot]",
                       "Note [B3 Handoff Visibility]",
                       "private Fiber directHandoff;",
                       "private final boolean handoffSlotArmed;",
                       "takeHandoffLocked()",
                       "directHandoff == f",
                       "directHandoff = null",
                       "handoffSlotArmed && c.runq.isEmpty() && directHandoff == null"):
            with self.subTest(marker=marker):
                self.assertIn(marker, src, f"Scheduler lost {marker}")

    def test_budget_outline_markers(self):
        src = _read(SCHEDULER)
        for marker in ("stepCapabilitySlow(int capId",
                       "stepCapabilityServe(Capability c, Fiber f)",
                       "finishPrepublishTerminal(Fiber f, int st, boolean fastRt)",
                       "finishTerminalArms(Capability c, Fiber f, int st)",
                       "FreqInlineSize"):
            with self.subTest(marker=marker):
                self.assertIn(marker, src, f"Scheduler lost {marker}")

    def test_check_runs_green_every_mode(self):
        _ensure_built(self)
        for mode, flags in MODES:
            with self.subTest(mode=mode):
                out = _assert_green(self, CHECK, TALLY, flags)
                self.assertIn("ok b3-slot-field-present", out)

    def test_regression_legs(self):
        _ensure_built(self)
        out = _assert_green(self, CHECK, TALLY, FAST_FLAGS)
        for leg in ("ok b3-slot-field-present",
                    "ok b3-slot-field-type",
                    "ok b3-pingpong-value",
                    "ok b3-pingpong-a-value",
                    "ok b3-pingpong-b-no-residue",
                    "ok b3-pingpong-final-ready",
                    "ok b3-slot-stash",
                    "ok b3-slot-consume",
                    "ok b3-slot-cleared",
                    "ok b3-fifo-order",
                    "ok b3-faulted-fast-refuses",
                    "ok b3-faulted-slow-serves",
                    "ok b3-e2e-token-home",
                    "ok b3-throughput-slot-floor",
                    "ok b3-throughput-queue-floor",
                    "ok b3-stm-retry-value",
                    "ok b3-stm-commit-sum",
                    "ok b3-fairness-counts",
                    "ok b3-budget-handoff-take",
                    "ok b3-budget-take-next",
                    "ok b3-budget-begin-fast",
                    "ok b3-budget-chain-next",
                    "ok b3-budget-step-cap",
                    "ok b3-budget-step-cap-slow",
                    "ok b3-budget-step-cap-serve",
                    "ok b3-budget-finish-slow",
                    "ok b3-budget-finish-prepublish",
                    "ok b3-budget-finish-terminal",
                    "ok b3-budget-batch",
                    "ok b3-budget-unmount",
                    "ok b3-budget-mount"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing regression leg {leg}")

    def test_throughput_reports_both_shapes(self):
        _ensure_built(self)
        out = _assert_green(self, CHECK, TALLY, FAST_FLAGS)
        self.assertRegex(out, r"b3-ns-per-hop slot=\d+ queue=\d+")
        self.assertRegex(out, r"b3-ns-per-commit \d+")


class HandoffB3Positive(unittest.TestCase):
    """Valid inputs keep working: order, wake shapes, retained checks."""

    def test_positive_legs(self):
        _ensure_built(self)
        out = _assert_green(self, CHECK, TALLY, None)
        for leg in ("ok b3-fairness-order",
                    "ok b3-fairness-counts",
                    "ok b3-multicap-ready",
                    "ok b3-multicap-queued",
                    "ok b3-multicap-slot-untouched",
                    "ok b3-cycle-dispatched",
                    "ok b3-cycle-yield-cycle",
                    "ok b3-throwto-delivered",
                    "ok b3-throwto-waiter-unlinked",
                    "ok b3-throwto-target-ready",
                    "ok b3-throwto-queued-ack"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing + leg {leg}")

    def test_retained_checks_stay_green(self):
        _ensure_built(self)
        for check, tally in RETAINED_DEFAULT:
            with self.subTest(check=check):
                _assert_green(self, check, tally, None)

    def test_retained_checks_stay_green_fast(self):
        _ensure_built(self)
        for check, tally in RETAINED_FAST:
            with self.subTest(check=check):
                _assert_green(self, check, tally, FAST_FLAGS)

    def test_no_benchmark_specific_prose(self):
        tokens = ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                  "contended-bank", "stm-contended", "mvar-pingpong",
                  "nofib", "NoFib")
        for path in (SCHEDULER, FIBER):
            current = [line for line in _read(path).splitlines()
                       if any(t in line for t in tokens)]
            old = _git_head(path).splitlines()
            old_hits = [line for line in old if any(t in line for t in tokens)]
            self.assertEqual(current, old_hits,
                             f"{path.name}: slice must add no benchmark-name lines")


class HandoffB3Negative(unittest.TestCase):
    """Refusals fail closed: null, mismatch, stale, starvation, no new flags."""

    def test_negative_legs(self):
        _ensure_built(self)
        out = _assert_green(self, CHECK, TALLY, None)
        for leg in ("ok b3-null-handoff-fiber",
                    "ok b3-null-post-fiber",
                    "ok b3-null-post-message",
                    "ok b3-target-mismatch-iae",
                    "ok b3-bad-cap-iae",
                    "ok b3-ready-refuse-unbound",
                    "ok b3-ready-refuse-done",
                    "ok b3-ready-refuse-blocked",
                    "ok b3-park-no-resume-ise",
                    "ok b3-stale-still-blocked",
                    "ok b3-stale-counted",
                    "ok b3-stale-not-queued",
                    "ok b3-shutdownslot-cleared",
                    "ok b3-empty-step-false",
                    "ok b3-empty-batch-idle"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing - leg {leg}")

    def test_no_new_runtime_flags(self):
        import json
        rev = _slice_rev()
        base = f"{rev}^" if rev else "HEAD"
        before = json.loads(subprocess.run(
            ["git", "show", f"{base}:docs/reports/flag-sprawl-registry.json"],
            cwd=str(REPO), capture_output=True, text=True,
            check=True, timeout=60).stdout)
        after = json.loads(
            (REPO / "docs/reports/flag-sprawl-registry.json").read_text(encoding="utf-8"))

        def entries(doc):
            return {(e["kind"], e["name"]): e for e in doc["flags"]}

        old, new = entries(before), entries(after)
        self.assertEqual(set(new), set(old), "registry must add no flags")
        for key, entry in new.items():
            with self.subTest(flag=key):
                prev = old[key]
                for field in ("bucket", "default", "production_reads",
                              "production_mentions", "hot_reads",
                              "first_hot_read", "values_seen", "defining",
                              "rationale"):
                    self.assertEqual(entry.get(field), prev.get(field),
                                     f"{key}: non-count field changed")
        changed = [k for k in new if new[k] != old[k]]
        if rev:
            self.assertGreaterEqual(len(changed), 2,
                                    f"exercised flags must bump after slice: {changed}")
        else:
            self.assertEqual(len(changed), 2,
                             f"exactly two exercised flags may bump: {changed}")
        for key in changed:
            with self.subTest(flag=key):
                self.assertIn(new[key]["bucket"], ("keep-user", "keep-diagnostic",
                                                   "retire-commit-default"),
                              f"{key}: unexpected bucket")
        for path in (SCHEDULER, FIBER):
            current = _read(path).count("System.getProperty")
            old_src = _git_head(path).count("System.getProperty")
            self.assertEqual(current, old_src, f"{path.name}: no new property reads")

    def test_flag_sprawl_audit_clean(self):
        proc = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"), "--check"],
            cwd=str(REPO), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         f"audit failed\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")

    def test_print_inlining_no_hot_blowout(self):
        _ensure_built(self)
        inline = ["-XX:+UnlockDiagnosticVMOptions", "-XX:+PrintInlining"]
        proc = _java_run(CHECK, FAST_FLAGS, extra_jvm=inline)
        if proc.returncode != 0 and "Unrecognized" in (proc.stderr + proc.stdout):
            self.skipTest("VM rejects PrintInlining flags; budget evidence stays bytecode-based")
        self.assertEqual(proc.returncode, 0,
                         f"check under PrintInlining failed\n{proc.stderr[-2000:]}")
        log = proc.stdout + proc.stderr
        # The B3 handoff/dispatch hot set: every method the slice keeps on
        # the fused wake/park/dequeue path plus its budget outlines.
        # Pre-existing over-budget slow shapes outside this set (e.g. the
        # 585 B slow finish, MVar slow entries) are out of scope and stay
        # exactly as the untouched baseline compiles them.
        hot_set = ("takeHandoffLocked", "takeNext", "tryBeginFastDispatch",
                   "tryChainNextLocked", "postHandoffWakeLocked",
                   "postHandoffWakeFallbackLocked", "runOne", "runFastDispatch",
                   "runFastDispatchBatch", "stepCapability", "stepCapabilitySlow",
                   "stepCapabilityServe", "stepBoundaryBatch", "enterChainedBatch",
                   "finishDoneAndChain", "finishFastDispatchSlow",
                   "finishPrepublishTerminal", "finishTerminalArms",
                   "readyLocked", "ready", "enqueueLocked", "dequeueLocked")
        import re
        hot_re = re.compile(
            r"(?:Scheduler|Fiber)::(?:" + "|".join(hot_set) + r")\b")
        hot = [ln for ln in log.splitlines()
               if "hot method too big" in ln and hot_re.search(ln)]
        self.assertEqual(hot, [], f"hot-site inline blowout: {hot[:5]}")
        if any("Scheduler::" in ln for ln in log.splitlines()):
            self.assertRegex(log, r"Scheduler::postHandoffWakeLocked.*inline \(hot\)",
                             "handoff wake never inlines at a hot site")


if __name__ == "__main__":
    unittest.main()
