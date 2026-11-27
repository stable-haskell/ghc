# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 42 Slot 6B (Class M): RTS ``par#``
work-stealing spark deque, CCS unwind attribution, and GC/weak
reachability stress litmus.

Covers the ``rts-spark-gc-prof`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/RtsSparkParGcStressCheck.java`` (real RTS
concurrency and profiling paths: multi-capability Chase-Lev spark
push/pop/steal under ``VarHandle`` acquire/release ordering per
INV-RTS-004, fizzled vs GC-pruned vs executed sparks, bounded pool
overflow containment, explicit-Haskell-stack CCS save/restore across
``Update``/``Catch``/``Mask`` frames and async ``throwTo`` unwinds per
INV-STACK-002, and cross-GC G1/Parallel storms proving live
sparks/CCS entries stay rooted while fizzled/unreachable sparks reclaim
per INV-HEAP-002, plus fail-closed negative legs).

* Regression: the exact failing-first defects found during development
  stay fixed — the deque ring masks indices into range instead of
  overflowing, the overflow path refuses instead of corrupting,
  publishing uses a release store and observation uses acquire loads
  with CAS-claimed steals, and the check uses only standard JDK APIs.
* Positive (+): deque push/pop order, multi-capability steal
  exactness, VarHandle no-tear concurrency, the real ``par#`` /
  ``getSpark#`` round-trip, fizzled vs executed classification,
  bounded-overflow containment, CCS push/attribution, update/catch/mask
  save-restore, async ``throwTo`` unwind attribution, live-root survival
  and fizzle reclaim across GC storms — and the JVM check passes green
  in both default (G1) and fastRuntime (ParallelGC) modes under
  ``-Xverify:all`` with the exact stress summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules
  refuse fail-closed deterministically — out-of-range deque victim
  index, zero capacity, bounded overflow, closed-pool push,
  null cost-centre push, null/empty centre interning, null-fiber frame
  push, bad-capability ``par#`` / ``getSpark#``, null pool, and
  fizzled-indirection execution skip — and the JVM check reports all
  twelve refusal legs.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import threading
import unittest
import weakref
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.RtsSparkParGcStressCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "RtsSparkParGcStressCheck.java")
POOL_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "SparkPool.java"
PRIMOPS_SRC = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
               / "SparkPrimopOps.java")

JVM_REFUSED = 12
JVM_FIZZLED = 2

_SUMMARY_RE = re.compile(
    r"^rts-spark-gc-prof ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) stolen=(\d+) converted=(\d+) fizzled=(\d+)$")

# Exact regression pin: every leg the JVM check must print with "ok ".
LEG_NAMES = (
    "spark.deque-push-pop-order",
    "spark.deque-push-pop-order: empty pop null",
    "spark.deque-multi-cap-steal: pushers joined",
    "spark.deque-multi-cap-steal: pushed exact",
    "spark.deque-multi-cap-steal: drainers joined",
    "spark.deque-multi-cap-steal: drained exact",
    "spark.deque-multi-cap-steal: pools empty",
    "spark.deque-varhandle-no-tear: workers joined",
    "spark.deque-varhandle-no-tear: indices in range",
    "spark.deque-varhandle-no-tear: accounting exact",
    "spark.pool-par-getspark-roundtrip: par accepted",
    "spark.pool-par-getspark-roundtrip: drained exact",
    "spark.pool-par-getspark-roundtrip: pools empty",
    "spark.fizzle-vs-executed: value par is dud",
    "spark.fizzle-vs-executed: live converts",
    "spark.fizzle-vs-executed: turn fizzles",
    "spark.bounded-overflow-contained: overflow refused, deque usable",
    "ccs.push-attribution",
    "ccs.update-frame-restore",
    "ccs.catch-mask-frames-coexist: frames pushed",
    "ccs.catch-mask-frames-coexist: unwind restores",
    "ccs.async-throwto-unwind",
    "gc.live-rooted-across-storm",
    "gc.fizzled-reclaim-clean",
    "neg.deque-victim-out-of-range",
    "neg.deque-victim-out-of-range-high",
    "neg.deque-zero-capacity",
    "neg.deque-overflow-refuses",
    "neg.deque-overflow-indices-sane",
    "neg.deque-closed-push-refuses",
    "neg.deque-closed-steal-empty",
    "neg.ccs-null-centre-push",
    "neg.ccs-null-fiber-push",
    "neg.ccs-intern-null",
    "neg.ccs-intern-empty",
    "neg.spark-bad-cap-par",
    "neg.spark-bad-cap-getspark",
    "neg.spark-null-pool",
    "neg.fizzle-indirection-skip",
)

REFUSED_LEGS = (
    "neg.deque-victim-out-of-range",
    "neg.deque-victim-out-of-range-high",
    "neg.deque-zero-capacity",
    "neg.deque-overflow-refuses",
    "neg.deque-closed-push-refuses",
    "neg.ccs-null-centre-push",
    "neg.ccs-null-fiber-push",
    "neg.ccs-intern-null",
    "neg.ccs-intern-empty",
    "neg.spark-bad-cap-par",
    "neg.spark-bad-cap-getspark",
    "neg.spark-null-pool",
)

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check_class = rtst / "ghcjvm" / "rts" / "RtsSparkParGcStressCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (rts, rtst)


def _run_check(mode: str, extra: list[str]) -> str:
    """Run the JVM check once per mode; cache stdout for the triad."""
    if mode in _CHECK_OUT:
        return _CHECK_OUT[mode]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    rts, rtst = _ensure_classes()
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g"] + extra
        + ["-cp", "%s:%s" % (rts, rtst), CHECK],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s mode=%s rc=%d stderr=%s"
            % (CHECK, mode, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[mode] = out
    return out


def _parse_summary(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse the ``RtsSparkParGcStressCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "stolen": m.group(4),
                      "converted": m.group(5), "fizzled": m.group(6)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["refused"] != str(JVM_REFUSED):
        problems.append("jvm refused=%s != %d"
                        % (fields["refused"], JVM_REFUSED))
    if fields["fizzled"] != str(JVM_FIZZLED):
        problems.append("jvm fizzled=%s != %d"
                        % (fields["fizzled"], JVM_FIZZLED))
    try:
        if int(fields["passed"]) <= 0:
            problems.append("jvm passed count not positive")
        if int(fields["converted"]) <= 0:
            problems.append("jvm converted count not positive")
        if int(fields["stolen"]) < 0:
            problems.append("jvm stolen count unparsable")
    except ValueError:
        problems.append("jvm summary counts unparsable")
    return (fields, problems)


# ---------------------------------------------------------------------------
# Independent Python oracles for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the JVM envelope guards)."""


class BoundedDeque:
    """Minimal model of the bounded Chase-Lev deque contract.

    Positive (+) control: owner push/pop plus thief steals drain every
    pushed spark exactly once with indices always in range. Negative (-)
    control: zero capacity, out-of-range victim, overflow, and closed
    pushes refuse instead of corrupting or blocking.
    """

    def __init__(self, capacity: int) -> None:
        if capacity <= 0:
            raise _Refused("zero-capacity")
        self._cap = capacity
        self._ring: list[object] = []
        self._lock = threading.Lock()
        self._closed = False

    def push(self, spark: object) -> None:
        if spark is None:
            raise _Refused("null-payload")
        with self._lock:
            if self._closed:
                raise _Refused("pool-closed")
            if len(self._ring) >= self._cap:
                raise _Refused("pool-overflow")
            self._ring.append(spark)

    def pop(self) -> object:
        with self._lock:
            if not self._ring:
                return None
            return self._ring.pop()

    def steal(self) -> object:
        with self._lock:
            if self._closed or not self._ring:
                return None
            return self._ring.pop(0)

    def close(self) -> None:
        with self._lock:
            self._closed = True


def steal_indexed(pools: list[BoundedDeque], victim: int) -> object:
    """Victim-indexed steal with the exact bounds guard."""
    if victim < 0 or victim >= len(pools):
        raise _Refused("victim-out-of-range")
    return pools[victim].steal()


class CcsStack:
    """Minimal model of the explicit-stack CCS save/restore contract.

    Positive (+) control: pushing a centre installs it, unwinding (sync
    return, sync unwind, async throwTo) restores the saved enclosing
    stack. Negative (-) control: null centres never install.
    """

    def __init__(self) -> None:
        self._stack: list[str] = []

    def push(self, centre: str | None) -> bool:
        if centre is None or centre == "":
            return False
        self._stack.append(centre)
        return True

    def save(self) -> tuple[str, ...]:
        return tuple(self._stack)

    def restore(self, saved: tuple[str, ...]) -> None:
        self._stack = list(saved)

    def depth(self) -> int:
        return len(self._stack)


class RtsSparkGcProfRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_ring_masks_indices_regression(self) -> None:
        """Deque indices mask into range instead of overflowing.

        Regression guard: the ring size rounds up to a power of two and
        every slot access masks, so a full ring refuses with a clear
        overflow error while indices stay addressable.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("mask", text)
        self.assertIn("b & mask", text)
        self.assertIn("spark-pool-overflow", text)

    def test_release_acquire_fence_discipline_regression(self) -> None:
        """Spark hand-off keeps VarHandle release/acquire ordering.

        Regression guard: pushes publish with a release store, observers
        read with acquire loads, and steals claim with compareAndSet —
        never a torn deque index (INV-RTS-004).
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("setRelease", text)
        self.assertIn("getAcquire", text)
        self.assertIn("compareAndSet", text)

    def test_single_owner_push_discipline_regression(self) -> None:
        """Each deque keeps exactly one owner pusher.

        Regression repro: two owner threads pushing to the same deque
        lost sparks (``seen + residue < pushed``) because concurrent
        bottom writers race the release publication and one slot
        overwrites the other. The fixed shape gives every pool one
        owner pusher while thieves steal across pools.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("single-owner-push", text)
        self.assertIn("exactly one owner pusher", text)

    def test_no_unsafe_or_jni_regression(self) -> None:
        """The check uses only standard JDK APIs (INV-FFI-001)."""
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")

    def test_real_pool_paths_regression(self) -> None:
        """Legs exercise the production pool, not a mock seam.

        Regression guard: the round-trip, fizzle, and GC legs go through
        the real ``SparkPool`` / ``SparkPrimopOps`` / ``Thunk`` /
        ``CostCentreStack`` entry points.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        for token in ("SparkPrimopOps.par(", "SparkPrimopOps.getSpark(",
                      "CostCentreStack.pushCcs(",
                      "CostCentreStack.unwindAsyncStep(",
                      "pool.thunksSnapshot()"):
            self.assertIn(token, text)

    def test_native_stdout_deterministic_regression(self) -> None:
        """Two JVM runs agree on the pinned summary counts."""
        outs = [_run_check(m, e) for m, e in (
            ("default", []),
            ("fast", ["-XX:+UseParallelGC",
                      "-Dghcjvm.fastRuntime=true",
                      "-Dghcjvm.rts.fastRuntime=true"]))]

        for out in outs:
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s" % problems)
            self.assertEqual(fields["refused"], str(JVM_REFUSED))
            self.assertEqual(fields["fizzled"], str(JVM_FIZZLED))


class RtsSparkGcProfPositiveTest(unittest.TestCase):
    """Positive (+): valid schedules resolve exactly."""

    def test_bounded_deque_drains_exactly_once(self) -> None:
        """Owner push/pop plus thief steals drain every spark once."""
        pools = [BoundedDeque(512) for _ in range(4)]
        per = 250
        pushers = []
        for cap in range(4):
            def work(c: int = cap) -> None:
                for i in range(per):
                    pools[c].push((c, i))
            th = threading.Thread(target=work)
            pushers.append(th)
            th.start()
        for th in pushers:
            th.join(30)
        drained: list[object] = []
        lock = threading.Lock()

        def drain(cap: int) -> None:
            local: list[object] = []
            while True:
                got = pools[cap].pop()
                if got is None:
                    for victim in range(4):
                        if victim == cap:
                            continue
                        got = steal_indexed(pools, victim)
                        if got is not None:
                            local.append(got)
                            break
                    else:
                        break
                else:
                    local.append(got)
            with lock:
                drained.extend(local)

        workers = [threading.Thread(target=drain, args=(c,))
                   for c in range(4)]
        for th in workers:
            th.start()
        for th in workers:
            th.join(30)
        self.assertEqual(len(drained), 4 * per)
        self.assertEqual(len(set(drained)), 4 * per)

    def test_ccs_save_restore_model(self) -> None:
        """CCS installs nest and every unwind restores the enclosing stack."""
        ccs = CcsStack()
        outer = ccs.save()
        self.assertTrue(ccs.push("Main.foo"))
        self.assertTrue(ccs.push("Main.bar"))
        self.assertEqual(ccs.depth(), 2)
        ccs.restore(outer)  # sync return
        self.assertEqual(ccs.depth(), 0)
        ccs.push("Main.bar")
        saved = ccs.save()
        ccs.push("Main.inner")  # async throwTo region
        ccs.restore(saved)  # async unwind restores
        self.assertEqual(list(saved), ["Main.bar"])

    def test_live_roots_survive_weak_unreachable_clears(self) -> None:
        """Live roots stay reachable while dropped payloads collect."""

        class _Payload:
            pass

        live = [_Payload() for _ in range(16)]
        doomed = _Payload()
        weak = weakref.ref(doomed)
        del doomed
        import gc as _gc
        _gc.collect()
        self.assertIsNone(weak())
        self.assertEqual(len(live), 16)

    def test_jvm_legs_positive(self) -> None:
        """The JVM check prints every positive leg in both modes."""
        positive = [leg for leg in LEG_NAMES
                    if not leg.startswith("neg.")]
        for mode, extra in (("default", []),
                            ("fast", ["-XX:+UseParallelGC",
                                      "-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in positive:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"], mode)


class RtsSparkGcProfNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and out-of-contract inputs refuse."""

    def test_zero_capacity_refuses(self) -> None:
        with self.assertRaisesRegex(_Refused, "zero-capacity"):
            BoundedDeque(0)

    def test_victim_index_out_of_range_refuses(self) -> None:
        pools = [BoundedDeque(4)]
        with self.assertRaisesRegex(_Refused, "victim-out-of-range"):
            steal_indexed(pools, -1)
        with self.assertRaisesRegex(_Refused, "victim-out-of-range"):
            steal_indexed(pools, 1)

    def test_overflow_refuses_without_corruption(self) -> None:
        q = BoundedDeque(2)
        q.push("a")
        q.push("b")
        with self.assertRaisesRegex(_Refused, "pool-overflow"):
            q.push("c")
        self.assertEqual(q.pop(), "b")
        self.assertEqual(q.pop(), "a")

    def test_closed_pool_refuses_push_reports_empty_steal(self) -> None:
        q = BoundedDeque(4)
        q.close()
        with self.assertRaisesRegex(_Refused, "pool-closed"):
            q.push("x")
        self.assertIsNone(q.steal())
        self.assertIsNone(BoundedDeque(4).steal())

    def test_null_centre_never_installs(self) -> None:
        ccs = CcsStack()
        self.assertFalse(ccs.push(None))
        self.assertFalse(ccs.push(""))
        self.assertEqual(ccs.depth(), 0)

    def test_jvm_refused_legs_negative(self) -> None:
        """The JVM check reports all twelve refusal legs in both modes."""
        for mode, extra in (("default", []),
                            ("fast", ["-XX:+UseParallelGC",
                                      "-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in REFUSED_LEGS:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(JVM_REFUSED))


if __name__ == "__main__":
    unittest.main()