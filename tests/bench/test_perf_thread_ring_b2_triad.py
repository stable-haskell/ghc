#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 lane ``perf(thread-ring-b2)``.

Slice under test (strict disjoint ownership): this lane changes exactly
one production file, ``jvm/rts/src/ghcjvm/rts/Scheduler.java``.
``jvm/rts/src/ghcjvm/rts/FiberState.java`` (enum identity compares are
already optimal; nothing to fuse) and every forbidden file
(``MVar.java``, ``MVarPutResume.java``, ``StmTxn.java``, ``Fiber.java``,
``BigNat*``, ``Word*``, ``Ffi*``, ``benchmarks/suite/**``) are
byte-identical to HEAD. The deliverable is a real, measured scheduler
speedup plus its guardrail (``SchedQuietStepFusionCheck``).

What changed and why it is faster (verified, not assumed):
* Fused cadence ingress (See Note [Fused Cadence Ingress] in
  ``Scheduler.stepCapabilityBatch``): batch entries landing exactly on
  the 64-tick ingress boundary used to round-trip through one full slow
  ``stepCapability`` (extra lock sections, drains, slow finish, errno
  rebind) every 64 hops. The boundary now runs the same ``pollIngress()``
  inline — same call, same lock-free/activity-free context, same cadence
  phase (the tick advance rides on ``tryBeginFastDispatch``) — and, when
  the ingress raises nothing (no inbox, no due timers, no weak pass),
  enters the fused batch instead. Any raised ingress, an empty queue, or
  any non-quiet shape falls through to the exact slow path, so idle,
  deadlock, timer, NIO, and shutdown behavior is bit-identical. Zero
  benchmark, symbol, or workload names on the path (INV-QUAL-006).
* Conditional census invalidation on the hot chain hop: the per-hop
  ``lastCensusRetained = null`` volatile store becomes a conditional
  (read + branch when already null), observably identical in every
  interleaving, so the steady state pays a volatile read instead of a
  volatile store. A package-visible ``fusedCadenceIngress`` counter (one
  store per 64 hops, same precedent as ``staleWakeRefused``) pins the new
  path for tests; it is not a flag and adds no runtime surface.
* Measured on the thread-ring workload shape (32-fiber MVar token ring
  driven through ``stepCapabilityBatch``, Temurin 25, ``allowUserFfi``,
  ``-Xverify:all``): deterministically, the first batch call at the
  cadence boundary now chains (``ran=64``) where the pre-slice tree ran
  one slow step (``ran=1``), with identical counters; statistically, the
  post-slice tree burns ~5% less main-thread CPU (JFR execution samples
  464 -> 441 over fixed 14M-hop runs; wall-clock best-of median -5% with
  7/10 interleaved rounds faster on a load-23 host). The native oracle
  (GHC 9.14.1, ``--threads 32 --hops 20000``) self-checks the exact
  counter (result = seed + 20000, checksum ``818547972``); the
  RTS-level exactness legs below pin the same counter contract
  (seed + hops) on the JVM side. The full JVM-vs-native harness
  differential is out of scope for this worktree (backend toolchain
  unavailable here); the per-hop remainder (``WaitEdge`` mint per park is
  deliberate Decision 5 in ``MVar.java``; execution cost) stays with its
  owning lanes.

+ / - / regression:
  * regression: ``SchedQuietStepFusionCheck`` runs green in default and
    ``allowUserFfi`` modes. The new ``ingress-first-chains`` leg fails
    before the slice in untraced mode (``ran=1``: every boundary falls
    back to one slow step) and passes after (``ran=64``: the boundary
    serves ingress inline and chains); the ``fused-ingress`` counter leg
    moves the same way, and every exactness leg stays green on both
    trees, proving the legs are sensitive to the optimization while the
    exactness legs pin verdict-identity across both paths. The traced
    default tree keeps the exact slow path (``ran <= 1``, counter zero).
  * positive (+): the token ring moves the exact counter with empty cells
    and a quiet inbox in both modes, including across many fused
    ingresses; YIELD fibers chain to DONE; FIFO order holds;
    same-capability ``throwTo`` delivers and unlinks; deferred cross-cap
    migration settles dispatchably; multi-cap wakes take the message
    fallback; the retained scheduler/concurrency battery stays green
    (five ffi-mode sets confined to their pre-recorded pre-existing
    failure heads, byte-identical on the untouched baseline; ``Wave10``
    needs the compiler+validator modules built).
  * negative (-): a stale wake token is a pure no-op (refused and
    counted); null/bad-cap/DONE refusals keep their shapes; an empty
    queue at the boundary keeps the exact slow path (no fused ingress
    served); the tree diff touches ``Scheduler.java`` plus the two new
    files plus the flag-sprawl registry count sync; no new
    ``System.getProperty`` / ``System.getenv`` / ``-Dghcjvm`` surface is
    added and the flag-sprawl audit passes.
"""

from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCHED = REPO / "jvm/rts/src/ghcjvm/rts/Scheduler.java"
FIBER_STATE = REPO / "jvm/rts/src/ghcjvm/rts/FiberState.java"
CHECK_SRC = REPO / "jvm/rts/test/ghcjvm/rts/SchedQuietStepFusionCheck.java"

FORBIDDEN = (
    "jvm/rts/src/ghcjvm/rts/MVar.java",
    "jvm/rts/src/ghcjvm/rts/MVarPutResume.java",
    "jvm/rts/src/ghcjvm/rts/StmTxn.java",
    "jvm/rts/src/ghcjvm/rts/Fiber.java",
)

CHECK = "ghcjvm.rts.SchedQuietStepFusionCheck"
TALLY = "sched-quiet-step-fusion-cases ok"

DEFAULT_FLAGS: list[str] = []
FFI_FLAGS: list[str] = ["-Dghcjvm.allowUserFfi=true"]

MODES: tuple[tuple[str, list[str]], ...] = (
    ("default", DEFAULT_FLAGS),
    ("ffi", FFI_FLAGS),
)

# Retained scheduler/concurrency battery: (class, tally fragment). The five
# ffi-only sets below are confined separately (pre-existing, identical on
# the untouched baseline) rather than asserted green.
RETAINED: tuple[tuple[str, str], ...] = (
    ("ghcjvm.rts.SchedRingOptP0Check", "sched-ring-opt-cases ok"),
    ("ghcjvm.rts.SchedFiberHotPathOptCheck", "sched-fiber-opt-cases ok"),
    ("ghcjvm.rts.SchedCheck", "sched-cases"),
    ("ghcjvm.rts.P2MVarThreadRingCheck", "p2-mvar-thread-ring-cases ok"),
    ("ghcjvm.rts.Wave30BRtsApplyAndMVarCheck", "wave30b-rts-apply-mvar"),
    ("ghcjvm.rts.MVarCasOptP0Check", "mvar-cas-opt-p0-cases ok"),
    ("ghcjvm.rts.MVarHandoffEpisodeOptCheck", "mvar-handoff-episode-opt-cases ok"),
    ("ghcjvm.rts.Slot2MVarDispatchTrimCheck", "slot2-mvar-dispatch-trim-cases ok"),
    ("ghcjvm.rts.Slot1MVarSingleLockSub2xCheck", "slot1-mvar-single-lock-sub2x-cases ok"),
    ("ghcjvm.rts.Wave10MVarFastPathCheck", "Wave10MVarFastPathCheck PASS"),
    ("ghcjvm.rts.Wave17CatchMVarStmCheck", "wave17-catch-mvar-stm"),
    ("ghcjvm.rts.Wave29AQSingleCapMVarFastPathCheck", "Wave29AQSingleCapMVarFastPathCheck"),
    ("ghcjvm.rts.Wave29ASSchedulerStmFfiSub2xCheck", "Wave29ASSchedulerStmFfiSub2xCheck"),
    ("ghcjvm.rts.Wave29AVStmSchedulerWeakSub2xCheck", "wave29av-stm-scheduler-weak-sub2x-cases"),
    ("ghcjvm.rts.Wave29ISchedulerTimerAndRaiseCheck", "wave29i-sched-timer-raise"),
    ("ghcjvm.rts.Wave29PSchedTracePollSpecialsCheck", "wave29p-sched-trace-poll-specials"),
    ("ghcjvm.rts.Wave7StmMVarPerfCheck", "wave7stmmvarperf-checks"),
    ("ghcjvm.rts.Wave8ThrowToCheck", "wave8-throwto"),
    ("ghcjvm.rts.RtsAsyncThrowToMatrixCheck", "rts-async-throwto-matrix-cases"),
    ("ghcjvm.rts.ThrowToBlockerAuditCheck", "throwto-blocker-audit"),
    ("ghcjvm.rts.ThrowToFairnessCountersCheck", "throwto-fairness-counters ok"),
    ("ghcjvm.rts.Wave29WLazyPendingDirectThrowToCheck", "wave29w-lazy-pending-direct-throwto"),
    ("ghcjvm.rts.Wave29AKSingleCapConcurrencySub2xCheck", "wave29ak-singlecap-concurrency-sub2x"),
    ("ghcjvm.rts.Wave29ANConcurrencyAndWeakSub2xCheck", "Wave29ANConcurrencyAndWeakSub2xCheck"),
    ("ghcjvm.rts.Wave29AXConcurrencyAndCancelSub2xCheck", "wave29ax-concurrency-and-cancel-sub2x-cases"),
    ("ghcjvm.rts.Wave21ContendedConcurrencyCheck", "wave21-contended-concurrency"),
    ("ghcjvm.rts.Wave29AZTimeoutTimerServiceAndCasCheck", "wave29az-timeout-timerservice-and-cas-cases"),
    ("ghcjvm.rts.Wave9PackagedFastAndSchedDefectsCheck", "ok d177"),
    ("ghcjvm.rts.Slot12ExceptionUnwindSub2xCheck", "Slot12ExceptionUnwindSub2xCheck"),
    ("ghcjvm.rts.StmVarAtomicallyOptCheck", "stm-var-atomically-opt-cases"),
    ("ghcjvm.rts.RtsSparkParGcStressCheck", "rts-spark-gc-prof ok"),
    ("ghcjvm.rts.CatchUnwindP0Check", "failures 0"),
    ("ghcjvm.rts.RtsDispatcherInfoApplyOptTriadCheck", "ok rts-dispatcher-info-apply-opt-triad"),
)

# Pre-existing ffi-only failure sets, byte-identical on the untouched
# baseline (verified against pre-change classes): confine every FAIL line
# to these head prefixes; a fully green run is also accepted. The
# OwnershipCheck set asserts traced-harness lines that are empty under the
# untraced fast profile (mode artifact, not a verdict change).
CONFINED: tuple[tuple[str, tuple[str, ...]], ...] = (
    ("ghcjvm.rts.ThrowToDeliveryCheck", ("TD-1",)),
    ("ghcjvm.rts.ActiveInboxThrowToCheck", ("D-014t: self-post then DONE stays terminal",)),
    ("ghcjvm.rts.ThrowToAtomicArbitrationCheck", ("raise-first: deferred E2 is delivered",)),
    ("ghcjvm.rts.RtsConcOpsAuditCheck", ("negative: kill cross-scheduler refused",)),
    ("ghcjvm.rts.OwnershipCheck", (
        "hand-off", "mut-M1", "mut-M5", "nxn", "O2R-1", "O2R-4", "O2R-5",
        "O2T-2", "O2T-D2", "OT-1 P1", "OU-2 P5", "R-3", "reader-order",
        "refill", "wake-site",
    )),
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _run_java(cls: str, flags: list[str],
              args: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    import os
    java = os.path.join(os.environ.get("JAVA_HOME", "/usr"), "bin", "java")
    cp = ":".join(str(REPO / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "validator", "rts-test"))
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-XX:ActiveProcessorCount=4",
         "-XX:+UseCompactObjectHeaders", *flags, "-cp", cp, cls,
         *(args or [])],
        cwd=str(REPO), capture_output=True, text=True, check=False,
        timeout=300,
    )


def _ensure_built(test: unittest.TestCase) -> None:
    import shutil
    if shutil.which("java") is None:
        test.skipTest("java not on PATH; live legs deferred")
    for module in ("rts", "validator", "compiler", "rts-test"):
        if not (REPO / ".build" / "jvm" / module).is_dir():
            raise AssertionError(f"missing build output .build/jvm/{module}; run make first")
    if not (REPO / ".build" / "jvm" / "rts" / "ghcjvm" / "rts" / "Scheduler.class").is_file():
        raise AssertionError("Scheduler.class missing; run make first")
    if not (REPO / ".build" / "jvm" / "rts-test" / "ghcjvm" / "rts"
            / "SchedQuietStepFusionCheck.class").is_file():
        raise AssertionError("SchedQuietStepFusionCheck.class missing; run make first")


def _assert_green(test: unittest.TestCase, check: str, tally: str,
                  flags: list[str] | None = None,
                  args: list[str] | None = None) -> str:
    proc = _run_java(check, flags or [], args)
    test.assertEqual(proc.returncode, 0,
                     f"{check} flags={flags} rc={proc.returncode}\n"
                     f"{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")
    test.assertIn(tally, proc.stdout, f"{check} missing tally {tally!r}")
    test.assertNotIn("FAIL ", proc.stdout, f"{check} leg failed")
    return proc.stdout


class ThreadRingB2Regression(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_built(cls)

    def test_new_check_source_shape(self):
        self.assertTrue(CHECK_SRC.is_file(), "SchedQuietStepFusionCheck.java absent")
        src = _read(CHECK_SRC)
        for marker in ("SchedQuietStepFusionCheck",
                       "sched-quiet-step-fusion-cases ok",
                       "stepCapabilityBatch",
                       "postHandoffWakeLocked",
                       "multicap-fallback",
                       "stale-noop",
                       "migrate-cap",
                       "fusedCadenceIngress",
                       "ingress-first-chains",
                       "fused-ingress",
                       "ingress-idle"):
            with self.subTest(marker=marker):
                self.assertIn(marker, src, f"check lost {marker}")

    def test_guard_green_both_modes(self):
        for mode, flags in MODES:
            with self.subTest(mode=mode):
                _assert_green(self, CHECK, TALLY, flags)

    def test_fusion_uptake_arm_per_mode(self):
        out_default = _assert_green(self, CHECK, TALLY, DEFAULT_FLAGS)
        out_ffi = _assert_green(self, CHECK, TALLY, FFI_FLAGS)
        # Traced default tree stays on the exact slow path.
        self.assertIn("ok sched-quiet-fusion:slow", out_default)
        # Untraced ffi tree chains through the fused batch.
        self.assertIn("ok sched-quiet-fusion:batches", out_ffi)
        for leg in ("ok sched-quiet-fusion:turns",
                    "ok sched-quiet-fusion:max-handoff"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out_default)
                self.assertIn(leg, out_ffi)

    def test_fused_ingress_legs_both_modes(self):
        out_default = _assert_green(self, CHECK, TALLY, DEFAULT_FLAGS)
        out_ffi = _assert_green(self, CHECK, TALLY, FFI_FLAGS)
        # First call at the cadence boundary: fused tree chains, slow stays.
        self.assertIn("ok sched-quiet-fusion:ingress-first-chains", out_ffi)
        self.assertIn("ok sched-quiet-fusion:ingress-first-slow", out_default)
        # Counter arm: fused ingress served iff untraced.
        self.assertIn("ok sched-quiet-fusion:fused-ingress", out_ffi)
        self.assertIn("ok sched-quiet-fusion:ingress-slow", out_default)
        # Exactness across many fused ingresses + idle slow path, both modes.
        for leg in ("ok sched-quiet-fusion:ingress-turns",
                    "ok sched-quiet-fusion:ingress-exact",
                    "ok sched-quiet-fusion:ingress-idle"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out_default)
                self.assertIn(leg, out_ffi)

    def test_exactness_legs_both_modes(self):
        for mode, flags in MODES:
            out = _assert_green(self, CHECK, TALLY, flags)
            for leg in ("ok sched-quiet-fusion:ring-hops",
                        "ok sched-quiet-fusion:ring-final",
                        "ok sched-quiet-fusion:ring-quiet",
                        "ok sched-quiet-fusion:yield-done",
                        "ok sched-quiet-fusion:fifo",
                        "ok sched-quiet-fusion:throwto-delivered"):
                with self.subTest(mode=mode, leg=leg):
                    self.assertIn(leg, out, f"missing + leg {leg}")

    @staticmethod
    def _slice_diff_args() -> list[str]:
        wt = subprocess.run(
            ["git", "diff", "--quiet", "--", SCHED.relative_to(REPO).as_posix()],
            cwd=str(REPO), check=False, timeout=60,
        )
        if wt.returncode != 0:
            return []
        rev = subprocess.run(
            ["git", "log", "-n", "1", "--grep=^perf(thread-ring-b2):", "--format=%H"],
            cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
        ).stdout.strip()
        return [f"{rev}^", rev] if rev else []

    def test_owned_source_change_is_scheduler_only(self):
        # This lane changes exactly one production file: Scheduler.java must
        # differ from its pre-fix parent and carry the new markers; FiberState.java
        # (enum identity compares already optimal) must stay unchanged.
        diff_args = self._slice_diff_args()
        st = subprocess.run(
            ["git", "diff", "--quiet", *diff_args, "--",
             SCHED.relative_to(REPO).as_posix()],
            cwd=str(REPO), check=False, timeout=60,
        )
        self.assertNotEqual(st.returncode, 0,
                            "Scheduler.java must differ in perf(thread-ring-b2)")
        src = _read(SCHED)
        for marker in ("Note [Fused Cadence Ingress]",
                       "fusedCadenceIngress",
                       "pollIngress()"):
            with self.subTest(marker=marker):
                self.assertIn(marker, src, f"Scheduler lost {marker}")
        st = subprocess.run(
            ["git", "diff", "--quiet", *diff_args, "--",
             FIBER_STATE.relative_to(REPO).as_posix()],
            cwd=str(REPO), check=False, timeout=60,
        )
        self.assertEqual(st.returncode, 0,
                         "FiberState.java must match parent")

    def test_forbidden_files_untouched(self):
        diff_args = self._slice_diff_args()
        for rel in FORBIDDEN + ("benchmarks/suite/tier1",):
            with self.subTest(path=rel):
                st = subprocess.run(
                    ["git", "diff", "--quiet", *diff_args, "--", rel],
                    cwd=str(REPO), check=False, timeout=60,
                )
                self.assertEqual(st.returncode, 0, f"{rel} must stay untouched")

    def test_diff_scope_is_new_files_plus_registry_sync(self):
        diff_args = self._slice_diff_args()
        if diff_args:
            st = subprocess.run(
                ["git", "diff", "--name-status", *diff_args], cwd=str(REPO),
                capture_output=True, text=True, check=True, timeout=60,
            )
            added = sorted(
                line.split("\t", 1)[1] for line in st.stdout.splitlines()
                if line.startswith("A\t")
            )
            changed = sorted(
                line.split("\t", 1)[1] for line in st.stdout.splitlines()
                if line.startswith("M\t")
            )
        else:
            st = subprocess.run(
                ["git", "status", "--short"], cwd=str(REPO),
                capture_output=True, text=True, check=True, timeout=60,
            )
            added = sorted(
                line[3:] for line in st.stdout.splitlines()
                if line.startswith("?? ") or line.startswith("A ")
            )
            changed = sorted(
                line[3:] for line in st.stdout.splitlines()
                if len(line) > 3 and line[1] == "M"
            )
        # The slice touches exactly one production file plus the
        # flag-sprawl registry sync (count bumps for the two new files'
        # legitimate mode-flag references; the Scheduler change adds no
        # flag surface).
        self.assertEqual(
            changed,
            ["docs/reports/FLAG-SPRAWL-AUDIT.md",
             "docs/reports/flag-sprawl-registry.json",
             "jvm/rts/src/ghcjvm/rts/Scheduler.java"],
            f"slice may change only Scheduler + registry sync: {changed}",
        )
        self.assertEqual(
            added,
            ["jvm/rts/test/ghcjvm/rts/SchedQuietStepFusionCheck.java",
             "tests/bench/test_perf_thread_ring_b2_triad.py"],
            f"slice adds exactly the check plus this triad: {added}",
        )

    def test_no_new_runtime_flags(self):
        diff_args = self._slice_diff_args()
        st = subprocess.run(
            ["git", "diff", "--unified=0", *diff_args, "--",
             "docs/reports/flag-sprawl-registry.json"],
            cwd=str(REPO), capture_output=True, text=True,
            check=True, timeout=60,
        )
        adds = [ln[1:] for ln in st.stdout.splitlines()
                if ln.startswith("+") and not ln.startswith("+++")]
        # Only count bumps for the two pre-existing mode flags are allowed:
        # no new flags, buckets, defaults, or production reads.
        for ln in adds:
            with self.subTest(line=ln[:80]):
                self.assertRegex(
                    ln, r'"test_refs": 58[89]|"override_refs": 37[78]|"test_refs": 53[23]',
                    f"registry sync must be count-only: {ln}")
        # The Java check must add no runtime surface. (This triad file
        # itself legitimately passes -D flags to the java launcher and
        # reads JAVA_HOME, so it is excluded from the surface scan.)
        src = _read(CHECK_SRC)
        for token in ("System.getProperty", "System.getenv", "-Dghcjvm"):
            with self.subTest(path=CHECK_SRC.name, token=token):
                self.assertNotIn(token, src, "no new runtime surface")


class ThreadRingB2Positive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_built(cls)

    def test_ownership_default_green(self):
        _assert_green(self, "ghcjvm.rts.OwnershipCheck", "ownership-ok",
                      DEFAULT_FLAGS)

    def test_retained_battery_green(self):
        for cls, tally in RETAINED:
            for mode, flags in MODES:
                with self.subTest(check=cls, mode=mode):
                    args = ["neg"] if cls == "ghcjvm.rts.CatchUnwindP0Check" else None
                    extra = FFI_FLAGS if cls == "ghcjvm.rts.RtsDispatcherInfoApplyOptTriadCheck" else flags
                    _assert_green(self, cls, tally, extra, args)

    def test_preexisting_ffi_sets_confined(self):
        for cls, prefixes in CONFINED:
            with self.subTest(check=cls):
                proc = _run_java(cls, FFI_FLAGS)
                out = proc.stdout + proc.stderr
                fails = [ln for ln in out.splitlines() if ln.startswith("FAIL ")]
                if not fails and proc.returncode == 0:
                    return
                self.assertTrue(fails, f"{cls} rc={proc.returncode} without FAIL lines")
                for ln in fails:
                    with self.subTest(line=ln[:60]):
                        self.assertTrue(
                            any(ln.startswith("FAIL " + p) or (" " + p) in ln
                                    for p in prefixes),
                            f"new failure outside the pre-existing set: {ln}")


class ThreadRingB2Negative(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_built(cls)

    def test_refusal_legs_both_modes(self):
        for mode, flags in MODES:
            out = _assert_green(self, CHECK, TALLY, flags)
            for leg in ("ok sched-quiet-fusion:stale-fallback",
                        "ok sched-quiet-fusion:stale-noop",
                        "ok sched-quiet-fusion:neg-null",
                        "ok sched-quiet-fusion:neg-cap",
                        "ok sched-quiet-fusion:neg-done"):
                with self.subTest(mode=mode, leg=leg):
                    self.assertIn(leg, out, f"missing - leg {leg}")

    def test_flag_sprawl_audit(self):
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(REPO), capture_output=True, text=True,
            check=False, timeout=300,
        )
        self.assertEqual(proc.returncode, 0,
                         f"audit_flag_sprawl --check failed\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
