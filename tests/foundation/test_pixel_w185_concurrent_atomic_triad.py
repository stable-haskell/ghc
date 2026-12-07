# SPDX-License-Identifier: Apache-2.0
"""Pixel W185 concurrent-atomic triad: fetch-NAND / CAS return-old, allocation-limit
zero/negative fail-closed transitions, and weak finalizer safety.

Scope (owned only): ``jvm/rts/src/ghcjvm/rts/AtomicNandOps.java``,
``jvm/rts/src/ghcjvm/rts/AddrPointerAtomicOps.java``,
``jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java``,
``jvm/rts/src/ghcjvm/rts/Weak.java``, plus this module. Upstream
``concurrent/should_run`` shapes (``AtomicPrimops`` fetch-NAND/CAS,
``allocLimit1`` limit delivery, ``T7970`` weak liveness/finalizer safety)
are read, never edited (INV-TEST-001..004).

Finding: a 58-case adversarial probe of the three invariant areas passes on
the current tree (fetch-NAND truth/loss on Addr and both ByteArray
representations, pointer CAS win/loss and exchange witnesses, limit
zero/negative/MIN_VALUE/exact-zero/disabled/re-armed/other-thread/buffered
transitions, weak double-finalize/addC-after-death/deRef-DUMMY/no-action/
non-Weak/50-weak finalize race). The gap this pixel closes is the missing
durable net: none of the zero-boundary, direct-negative-set, or
explicit-finalize single-winner edges is pinned by a committed harness, so
this module pins them with source predicates, exact-leg runtime runs, and
three failing-first syntheses modelling the real defect classes (NEW-instead
of-OLD witness, D-112 split charge, bare-null loser publication).

INV-QUAL-007 triad mapping (all legs in this module):

* regression: the fixed sources pass the return-old/atomic-claim/DUMMY
  predicates while three single-span syntheses (NEW witness in
  ``AtomicNandOps.addr``, split read/write charge in
  ``AllocationCounterOps.chargeCurrent``, bare-null loser in
  ``Weak.deadWeakResult``) fail the same predicates and go red at runtime
  (NAND truth legs, charge hammer, second-finalize/race legs); the fixed
  tree runs every harness green.
* positive (+): valid, boundary, and testsuite-mirror inputs end to end:
  NAND ``~(old & operand)`` truth with OLD witnesses on loss, pointer CAS
  win/loss and exchange OLD witnesses, limit enable/set/charge/poll trips
  with the exact ``allocationLimitExceeded`` payload and 300 KiB grace
  reset, masked/exact-zero/disabled quiet legs, buffered-path transitions,
  weak single-winner finalize with frozen action, registry unlink, and the
  ``allocLimit1`` flow legs.
* negative (-): out-of-contract shapes fail closed at runtime with counters
  and flags untouched: null/closed/read-only/misaligned/frozen/out-of-span
  atomics, garbage limit carriers, null fibers, non-Weak finalize; the
  owned sources carry no test-name special-casing and none of the three
  broken synthesis shapes.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

NANDOPS = ROOT / "jvm/rts/src/ghcjvm/rts/AtomicNandOps.java"
PTROPS = ROOT / "jvm/rts/src/ghcjvm/rts/AddrPointerAtomicOps.java"
ALLOCCOUNTER = ROOT / "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java"
WEAK = ROOT / "jvm/rts/src/ghcjvm/rts/Weak.java"

if os.environ.get("BUILD_ROOT"):
    _br = Path(os.environ["BUILD_ROOT"])
    BUILD_ROOT = _br if _br.is_absolute() else ROOT / _br
else:
    BUILD_ROOT = ROOT / ".build"
RTS = BUILD_ROOT / "jvm" / "rts"
RTS_TEST = BUILD_ROOT / "jvm" / "rts-test"

_PINNED_JAVA_HOME = Path(
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
    "/Library/Java/JavaVirtualMachines/temurin-25.jdk/Contents/Home")


def _java_home() -> Path | None:
    for cand in (os.environ.get("JAVA_HOME"), str(_PINNED_JAVA_HOME)):
        if cand:
            home = Path(cand)
            if (home / "bin" / "java").is_file() and (home / "bin" / "javac").is_file():
                return home
    return None


CHECK_TIMEOUT_S = 300

# Embedded runtime driver (package ghcjvm.rts): pins exactly the edges no
# committed harness covers. Compiled to a temp dir against the built RTS;
# every leg prints "ok <name>" and any failure exits nonzero.
DRIVER_SRC = r"""// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

public final class W185ConcurrentAtomicDriver {
  private W185ConcurrentAtomicDriver() {}

  static int checks;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
  }

  static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during w185 driver");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  static final Info BOX_INFO = Info.constructor("W185Driver.Box", 1, new byte[] {Abi.REP_REF});
  static final Info ACT_FUN =
      Info.blockWithFormal(new FailCode(), 0, Abi.FUNCTION, "w185-act", 0, 0, 1, 0, 0);

  static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  static Fiber rootFiber(Scheduler s) {
    return s.newRoot(0, 1000, 64, false,
        Info.blockWithFormal(new FailCode(), 0, Abi.FUNCTION, "w185-dummy", 0, 0, 0, 0, 0),
        false);
  }

  static void nandReturnOld() {
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr a = seg.addr(0);
      seg.segment().set(ValueLayout.JAVA_LONG, 0, 10L);
      long w = AtomicNandOps.addr(a, 6L, 10L);
      check("nand-win-old", w == 10L, "w=" + w);
      check("nand-win-store", a.atomicReadWord() == ~(10L & 6L), "store");
      long live = a.atomicReadWord();
      long w2 = AtomicNandOps.addr(a, 6L, 999L);
      check("nand-loss-live", w2 == live, "w2=" + w2);
      check("nand-loss-nostore", a.atomicReadWord() == live, "drift");
      seg.segment().set(ValueLayout.JAVA_LONG, 0, 0L);
      long w3 = AtomicNandOps.addr(a, 0L, 0L);
      check("nand-zero-old", w3 == 0L, "w3=" + w3);
      check("nand-zero-store", a.atomicReadWord() == -1L, "store");
    }
    ByteArray arr = ByteArrayOps.newPinnedByteArray(16);
    ByteArrayOps.atomicWriteWord(arr, 0, 7L);
    long w = AtomicNandOps.array(arr, 0, 3L, 7L);
    check("nand-arr-win-old", w == 7L, "w=" + w);
    check("nand-arr-win-store", ByteArrayOps.atomicReadWord(arr, 0) == ~(7L & 3L), "store");
    long live = ByteArrayOps.atomicReadWord(arr, 0);
    long w2 = AtomicNandOps.array(arr, 0, 3L, 12345L);
    check("nand-arr-loss-live", w2 == live, "w2=" + w2);
    check("nand-arr-loss-nostore", ByteArrayOps.atomicReadWord(arr, 0) == live, "drift");
  }

  static void install(NativeSegment src, long cell, NativeSegment target, long targetOff) {
    src.setLong(cell, target.baseAddress() + targetOff);
    Addr.installPointerCells(src, Map.of(cell, new Addr.PointerTarget(target, targetOff)));
  }

  static void pointerReturnOld() {
    try (NativeSegment src = new NativeSegment(16);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr w = AddrPointerAtomicOps.casAddr(base, t0.addr(0), t1.addr(0));
      check("ptr-cas-win-old", w.profile() == Addr.Profile.NATIVE && w.owner == t0, "witness");
      check("ptr-cas-win-store", src.getLong(0) == t1.baseAddress(), "store");
      Addr w2 = AddrPointerAtomicOps.casAddr(base, t0.addr(0), t0.addr(0));
      check("ptr-cas-loss-live", w2.profile() == Addr.Profile.NATIVE && w2.owner == t1, "witness");
      check("ptr-cas-loss-nostore", src.getLong(0) == t1.baseAddress(), "drift");
      Addr w3 = AddrPointerAtomicOps.exchangeAddr(base, t0.addr(0));
      check("ptr-xchg-old", w3.profile() == Addr.Profile.NATIVE && w3.owner == t1, "witness");
      check("ptr-xchg-store", src.getLong(0) == t0.baseAddress(), "store");
    }
  }

  static void limitZeroNoTrip() {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId tid = ThreadId.forFiber(f);
    MallocOps.invokeForeign(
        "rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    AllocationCounterOps.setCurrent(f, 0L);
    int rc = Dispatcher.pollAsync(f, "w185-zero");
    check("lim-zero-quiet", rc != Abi.RAISE && !f.deliveringAsync, "rc=" + rc);
    MallocOps.invokeForeign(
        "rts_disableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
  }

  static void limitNegativeTrips() {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId tid = ThreadId.forFiber(f);
    MallocOps.invokeForeign(
        "rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    AllocationCounterOps.setCurrent(f, -1L);
    int rc = Dispatcher.pollAsync(f, "w185-neg");
    check("lim-neg-raise", rc == Abi.RAISE, "rc=" + rc);
    check("lim-neg-delivering", f.deliveringAsync && f.raised != null, "delivering");
    check("lim-neg-payload",
        f.raised.payload() == RtsExceptions.allocationLimitExceeded(), "payload=" + f.raised);
    check("lim-neg-grace", f.allocCounter.get() == 300L * 1024L, "counter=" + f.allocCounter.get());
    f.deliveringAsync = false;
    f.raised = null;
    int rc2 = Dispatcher.pollAsync(f, "w185-neg-quiet");
    check("lim-neg-quiet-after", rc2 != Abi.RAISE, "rc2=" + rc2);
  }

  static void limitMinValueTrips() {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId tid = ThreadId.forFiber(f);
    MallocOps.invokeForeign(
        "rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    AllocationCounterOps.setCurrent(f, Long.MIN_VALUE);
    int rc = Dispatcher.pollAsync(f, "w185-min");
    check("lim-min-raise", rc == Abi.RAISE, "rc=" + rc);
  }

  static void limitDisabledNegativeNoTrip() {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId.forFiber(f);
    AllocationCounterOps.setCurrent(f, -5L);
    int rc = Dispatcher.pollAsync(f, "w185-dis");
    check("lim-disneg-quiet", rc != Abi.RAISE && !f.deliveringAsync, "rc=" + rc);
    ThreadId tid = ThreadId.forFiber(f);
    MallocOps.invokeForeign(
        "rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    int rc2 = Dispatcher.pollAsync(f, "w185-reenable");
    check("lim-reenable-raise", rc2 == Abi.RAISE, "rc2=" + rc2);
    f.deliveringAsync = false;
    f.raised = null;
    MallocOps.invokeForeign(
        "rts_disableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    AllocationCounterOps.setCurrent(f, -7L);
    int rc3 = Dispatcher.pollAsync(f, "w185-disable-neg");
    check("lim-disable-neg-quiet", rc3 != Abi.RAISE && !f.deliveringAsync, "rc3=" + rc3);
  }

  static void limitExactZeroBoundary() {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId tid = ThreadId.forFiber(f);
    MallocOps.invokeForeign(
        "rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    AllocationCounterOps.setCurrent(f, 5L);
    AllocationCounterOps.chargeCurrent(f, 5L);
    check("lim-exact-zero", AllocationCounterOps.readCurrent(f) == 0L, "counter");
    int rc = Dispatcher.pollAsync(f, "w185-exact-zero");
    check("lim-exact-zero-quiet", rc != Abi.RAISE && !f.deliveringAsync, "rc=" + rc);
    AllocationCounterOps.chargeCurrent(f, 1L);
    int rc2 = Dispatcher.pollAsync(f, "w185-one-past");
    check("lim-onepast-raise", rc2 == Abi.RAISE, "rc2=" + rc2);
  }

  static void limitOtherThreadNegative() {
    Scheduler s = new Scheduler(1);
    Fiber cur = rootFiber(s);
    Fiber tgt = rootFiber(s);
    ThreadId peer = ThreadId.forFiber(tgt);
    MallocOps.invokeForeign(
        "rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {peer});
    check("lim-other-set", AllocationCounterOps.setOther(cur, -3L, peer) == Abi.RETURN, "status");
    int rc = Dispatcher.pollAsync(tgt, "w185-other-neg");
    check("lim-other-raise", rc == Abi.RAISE, "rc=" + rc);
    check("lim-other-payload", tgt.raised != null
        && tgt.raised.payload() == RtsExceptions.allocationLimitExceeded(), "payload");
    check("lim-other-cur-clean", AllocationCounterOps.readCurrent(cur) == 0L, "cur");
  }

  static void limitBufferedPaths() {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId tid = ThreadId.forFiber(f);
    MallocOps.invokeForeign(
        "rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    AllocationCounterOps.setCurrent(f, 1024L);
    AllocationCounterOps.enterNurseryBuffering(f);
    for (int k = 0; k < 100; k++) {
      AllocationCounterOps.chargeCurrent(f, 16L);
    }
    check("buf-logical", AllocationCounterOps.readCurrent(f) == 1024L - 1600L, "read");
    int rc = Dispatcher.pollAsync(f, "w185-buf");
    check("buf-raise", rc == Abi.RAISE, "rc=" + rc);
    check("buf-payload", f.raised != null
        && f.raised.payload() == RtsExceptions.allocationLimitExceeded(), "payload");
    f.deliveringAsync = false;
    f.raised = null;
    AllocationCounterOps.exitNurseryBuffering(f);
    AllocationCounterOps.setCurrent(f, 1024L);
    AllocationCounterOps.enterNurseryBuffering(f);
    AllocationCounterOps.chargeCurrent(f, 100L);
    AllocationCounterOps.setCurrent(f, 50L);
    check("buf-set-installs", AllocationCounterOps.readCurrent(f) == 50L, "read");
    int rc2 = Dispatcher.pollAsync(f, "w185-buf-quiet");
    check("buf-set-quiet", rc2 != Abi.RAISE && !f.deliveringAsync, "rc2=" + rc2);
    AllocationCounterOps.setCurrent(f, -1L);
    int rc3 = Dispatcher.pollAsync(f, "w185-buf-neg");
    check("buf-setneg-raise", rc3 == Abi.RAISE, "rc3=" + rc3);
    AllocationCounterOps.exitNurseryBuffering(f);
  }

  static void weakFinalizerSafety() {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    Weak.mk(mut, box("k1"), box("v1"), act());
    Weak w = (Weak) mut.r[0];
    Weak.addC(mut, LibdwDisabled.poolReleaseAddress(), Addr.pure(8), 0L, Addr.pure(0), w);
    check("weak-addc-ok", mut.w[0] == 1, "w0=" + mut.w[0]);
    int st1 = Weak.finalizeExplicit(mut, w);
    check("weak-first-win", st1 == Abi.RETURN && mut.w[0] == 1, "w0=" + mut.w[0]);
    check("weak-first-action", mut.r[0] != null && mut.r[0] != Weak.DUMMY, "action dropped");
    check("weak-cleared", w.cFinalizerCount() == 0, "count=" + w.cFinalizerCount());
    check("weak-unlinked", Weak.registrySize() == 0, "size=" + Weak.registrySize());
    int st2 = Weak.finalizeExplicit(mut, w);
    check("weak-second-loser", st2 == Abi.RETURN && mut.w[0] == 0, "w0=" + mut.w[0]);
    check("weak-second-dummy", mut.r[0] == Weak.DUMMY, "r0 not DUMMY");
    int st3 = Weak.addC(mut, LibdwDisabled.poolReleaseAddress(),
        Addr.pure(8), 0L, Addr.pure(0), w);
    check("weak-addc-dead", st3 == Abi.RETURN && mut.w[0] == 0, "w0=" + mut.w[0]);
    check("weak-addc-noprepend", w.cFinalizerCount() == 0, "count");
    int st4 = Weak.deRef(probe, w);
    check("weak-deref-dead", st4 == Abi.RETURN && probe.w[0] == 0, "w0=" + probe.w[0]);
    check("weak-deref-dummy", probe.r[0] == Weak.DUMMY, "r0 not DUMMY");
    Weak.resetForTest();
    Weak.mkNoFinalizer(mut, box("k"), box("v"));
    Weak wn = (Weak) mut.r[0];
    int stn = Weak.finalizeExplicit(mut, wn);
    check("weak-noaction-dummy", stn == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY,
        "w0=" + mut.w[0]);
    int stx = Weak.finalizeExplicit(mut, new Object());
    check("weak-nonweak-fault", stx == Abi.FAULT && mut.faultMessage() != null
        && mut.faultMessage().contains("REFUSED"), "fault=" + mut.faultMessage());
    Weak.resetForTest();
  }

  static void weakConcurrentFinalizeRace() throws Exception {
    Weak.resetForTest();
    int n = 50;
    List<Weak> weaks = new ArrayList<>();
    Fiber mut = fresh();
    for (int i = 0; i < n; i++) {
      Weak.mk(mut, box("k" + i), box("v" + i), act());
      weaks.add((Weak) mut.r[0]);
    }
    java.util.concurrent.atomic.AtomicInteger winners = new java.util.concurrent.atomic.AtomicInteger();
    AtomicReference<Throwable> failure = new AtomicReference<>();
    CountDownLatch ready = new CountDownLatch(2);
    CountDownLatch start = new CountDownLatch(1);
    Runnable worker = () -> {
      ready.countDown();
      try {
        if (!start.await(2, TimeUnit.SECONDS)) {
          throw new AssertionError("start timeout");
        }
        Fiber f = fresh();
        for (Weak w : weaks) {
          int st = Weak.finalizeExplicit(f, w);
          if (st != Abi.RETURN) {
            throw new AssertionError("bad status " + st);
          }
          if (f.w[0] == 1) {
            winners.incrementAndGet();
            if (f.r[0] == null || f.r[0] == Weak.DUMMY) {
              throw new AssertionError("winner without action");
            }
          } else if (f.r[0] != Weak.DUMMY) {
            throw new AssertionError("loser without DUMMY");
          }
        }
      } catch (Throwable t) {
        failure.compareAndSet(null, t);
      }
    };
    Thread a = new Thread(worker, "w185-fin-1");
    Thread b = new Thread(worker, "w185-fin-2");
    a.setDaemon(true);
    b.setDaemon(true);
    a.start();
    b.start();
    if (!ready.await(2, TimeUnit.SECONDS)) {
      throw new AssertionError("workers not ready");
    }
    start.countDown();
    a.join(30_000);
    b.join(30_000);
    check("weak-race-joined", !a.isAlive() && !b.isAlive(), "hang");
    if (failure.get() != null) {
      throw new AssertionError("worker failed", failure.get());
    }
    check("weak-race-single", winners.get() == n, "winners=" + winners.get());
    check("weak-race-drained", Weak.registrySize() == 0, "size=" + Weak.registrySize());
    Weak.resetForTest();
  }

  static void chargeHammerExact() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    int writers = 8;
    int perWriter = 10000;
    AllocationCounterOps.setCurrent(f, (long) writers * perWriter);
    CountDownLatch ready = new CountDownLatch(writers);
    CountDownLatch start = new CountDownLatch(1);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] threads = new Thread[writers];
    for (int i = 0; i < writers; i++) {
      threads[i] = new Thread(() -> {
        ready.countDown();
        try {
          if (!start.await(2, TimeUnit.SECONDS)) {
            throw new AssertionError("start timeout");
          }
          for (int j = 0; j < perWriter; j++) {
            AllocationCounterOps.chargeCurrent(f, 1L);
          }
        } catch (Throwable t) {
          failure.compareAndSet(null, t);
        }
      }, "w185-hammer-" + i);
      threads[i].setDaemon(true);
      threads[i].start();
    }
    if (!ready.await(5, TimeUnit.SECONDS)) {
      throw new AssertionError("hammer workers not ready");
    }
    start.countDown();
    for (Thread t : threads) {
      t.join(60_000);
      if (t.isAlive()) {
        throw new AssertionError("hammer worker hung");
      }
    }
    if (failure.get() != null) {
      throw new AssertionError("hammer worker failed", failure.get());
    }
    check("charge-hammer-exact", AllocationCounterOps.readCurrent(f) == 0L,
        "counter=" + AllocationCounterOps.readCurrent(f));
  }

  static void negativeRefusals() {
    Fiber mut = fresh();
    try {
      Weak.finalizeExplicit(null, new Object());
      check("neg-null-fiber-finalize", false, "admitted");
    } catch (NullPointerException e) {
      check("neg-null-fiber-finalize", true, "thrown");
    }
    try {
      AllocationCounterOps.setCurrent(null, 1L);
      check("neg-null-fiber-set", false, "admitted");
    } catch (NullPointerException e) {
      check("neg-null-fiber-set", true, "thrown");
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      try {
        AddrPointerAtomicOps.casAddr(null, Addr.nullAddr(), seg.addr(0));
        check("neg-null-addr-cas", false, "admitted");
      } catch (IllegalStateException e) {
        check("neg-null-addr-cas", true, "thrown");
      }
    }
  }

  public static void main(String[] args) throws Exception {
    nandReturnOld();
    pointerReturnOld();
    limitZeroNoTrip();
    limitNegativeTrips();
    limitMinValueTrips();
    limitDisabledNegativeNoTrip();
    limitExactZeroBoundary();
    limitOtherThreadNegative();
    limitBufferedPaths();
    weakFinalizerSafety();
    weakConcurrentFinalizeRace();
    chargeHammerExact();
    negativeRefusals();
    System.out.println("w185-driver-cases " + checks);
  }
}
"""

# Exact single-span pre-fix syntheses; each replaces one frozen line with the
# real historical/broken shape. Kept literal so any reshaping of the fix
# loudly updates the synthesis instead of silently testing the wrong delta.
_S1_NAND_SPAN = "    return address.casWord(expected, ~(expected & operand));"
_S1_NAND_BROKEN = "    return ~(expected & operand);"
_S2_CHARGE_SPAN = "      f.allocCounter.getAndAdd(-bytes);"
_S2_CHARGE_BROKEN = "      f.allocCounter.set(f.allocCounter.get() - bytes);"
_S3_LOSER_SPAN = """\
  private static int deadWeakResult(Fiber f) {
    f.w[0] = 0;
    f.r[0] = DUMMY;
    return Abi.RETURN;
  }"""
_S3_LOSER_BROKEN = """\
  private static int deadWeakResult(Fiber f) {
    f.w[0] = 0;
    f.r[0] = null;
    return Abi.RETURN;
  }"""


def _s1_prefixed(source: str) -> str:
    if _S1_NAND_SPAN not in source:
        raise AssertionError("S1 addr span changed; update the synthesis")
    replay = source.replace(_S1_NAND_SPAN, _S1_NAND_BROKEN, 1)
    if _S1_NAND_SPAN in replay:
        raise AssertionError("S1 synthesis failed to excise the span")
    return replay


def _s2_prefixed(source: str) -> str:
    if _S2_CHARGE_SPAN not in source:
        raise AssertionError("S2 charge span changed; update the synthesis")
    replay = source.replace(_S2_CHARGE_SPAN, _S2_CHARGE_BROKEN, 1)
    if _S2_CHARGE_SPAN in replay:
        raise AssertionError("S2 synthesis failed to excise the span")
    return replay


def _s3_prefixed(source: str) -> str:
    if _S3_LOSER_SPAN not in source:
        raise AssertionError("S3 loser span changed; update the synthesis")
    replay = source.replace(_S3_LOSER_SPAN, _S3_LOSER_BROKEN, 1)
    if "f.r[0] = DUMMY;" in replay.split("private static int deadWeakResult")[1].split("}")[0]:
        raise AssertionError("S3 synthesis failed to excise the span")
    return replay


def _run_child(argv: list[str], timeout_s: int) -> tuple[int, str]:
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


def _code_text(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    import re

    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(line.split("//", 1)[0] for line in text.splitlines())


class PixelW185ConcurrentAtomicTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java_home = _java_home()
        missing = [p for p in (RTS, RTS_TEST) if not p.exists()]
        if cls.java_home is None or missing:
            raise unittest.SkipTest(
                "missing build inputs (run make rts-build-fast "
                "rts-test-build-fast): %s" % (missing or ["no working JDK"]))
        cls.java = str(cls.java_home / "bin" / "java")
        cls.javac = str(cls.java_home / "bin" / "javac")
        code, out = _run_child([cls.java, "-version"], 60)
        if code != 0:
            raise unittest.SkipTest("no working java: %s" % out)
        cls.workdir = Path(tempfile.mkdtemp(prefix="w185-driver-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir), True)
        srcdir = cls.workdir / "src"
        srcdir.mkdir(parents=True, exist_ok=True)
        cls.driver_classes = cls.workdir / "classes"
        cls.driver_classes.mkdir(parents=True, exist_ok=True)
        driver_src = srcdir / "W185ConcurrentAtomicDriver.java"
        driver_src.write_text(DRIVER_SRC, encoding="utf-8")
        code, out = _run_child(
            [cls.javac, "-Xlint:all", "-Werror", "-d", str(cls.driver_classes),
             "-cp", str(RTS), str(driver_src)], CHECK_TIMEOUT_S)
        if code != 0:
            raise AssertionError("driver javac failed:\n" + out)
        cls.nand_src = NANDOPS.read_text(encoding="utf-8")
        cls.charge_src = ALLOCCOUNTER.read_text(encoding="utf-8")
        cls.weak_src = WEAK.read_text(encoding="utf-8")
        cls._fixed_cache: dict[tuple[str, tuple[str, ...]], tuple[int, str]] = {}

    def _run_main(self, main: str, extra_cp: list[str] | None = None,
                  extra_flags: list[str] | None = None) -> tuple[int, str]:
        if extra_cp is None:
            key = (main, tuple(extra_flags or ()))
            if key not in self._fixed_cache:
                cp = os.pathsep.join([str(self.driver_classes), str(RTS_TEST), str(RTS)])
                self._fixed_cache[key] = _run_child(
                    [self.java, "-Xmx1g", "-Xverify:all",
                     "--enable-native-access=ALL-UNNAMED",
                     *(extra_flags or []), "-cp", cp, main], CHECK_TIMEOUT_S)
            return self._fixed_cache[key]
        cp = os.pathsep.join(
            [str(p) for p in extra_cp]
            + [str(self.driver_classes), str(RTS_TEST), str(RTS)])
        return _run_child(
            [self.java, "-Xmx1g", "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
             *(extra_flags or []), "-cp", cp, main], CHECK_TIMEOUT_S)

    def _compile_overlay(self, filename: str, source_text: str, workdir: Path) -> Path:
        src = workdir / filename
        src.write_text(source_text, encoding="utf-8")
        outdir = workdir / "classes"
        outdir.mkdir(parents=True, exist_ok=True)
        code, out = _run_child(
            [self.javac, "-Xlint:all", "-Werror", "-d", str(outdir),
             "-cp", str(RTS), str(src)], CHECK_TIMEOUT_S)
        if code != 0:
            raise AssertionError("overlay javac failed:\n" + out)
        return outdir

    # ---- regression: predicates pin the frozen shapes ----

    def test_regression_nand_return_old_pinned(self) -> None:
        self.assertIn(
            "return address.casWord(expected, ~(expected & operand));", self.nand_src,
            "regression: AtomicNandOps.addr lost the OLD-witness return")
        self.assertIn(
            "return ByteArrayOps.casInt64(array, index, expected, ~(expected & operand));",
            self.nand_src,
            "regression: AtomicNandOps.array lost the OLD-witness return")

    def test_regression_charge_atomic_rmw_pinned(self) -> None:
        self.assertIn("f.allocCounter.getAndAdd(-bytes);", self.charge_src,
                      "regression: chargeCurrent lost the atomic RMW (D-112 hole)")

    def test_regression_weak_claim_safety_pinned(self) -> None:
        self.assertEqual(
            self.weak_src.count("STATE.setRelease(w, DEAD);"), 3,
            "regression: Weak lost a monitor-held LIVE->DEAD claim store")
        self.assertEqual(
            self.weak_src.count("f.r[0] = DUMMY;"), 3,
            "regression: Weak lost a DUMMY loser/dead publication")
        self.assertIn("validateCFinalizers(due);", self.weak_src,
                      "regression: Weak lost the pre-claim C-finalizer validation")
        self.assertIn(_S3_LOSER_SPAN, self.weak_src,
                      "regression: Weak deadWeakResult left the DUMMY span")

    def test_regression_s1_new_witness_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w185-s1-") as tmp:
            overlay = self._compile_overlay(
                "AtomicNandOps.java", _s1_prefixed(self.nand_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.AtomicNandCheck", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S1 overlay must fail:\n" + output)
        self.assertIn("FAIL addr-truth", output,
                      "S1 must break the addr OLD-witness legs:\n" + output)

    def test_regression_s2_split_charge_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w185-s2-") as tmp:
            overlay = self._compile_overlay(
                "AllocationCounterOps.java", _s2_prefixed(self.charge_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W185ConcurrentAtomicDriver", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S2 overlay must fail:\n" + output)
        self.assertIn("FAIL charge-hammer-exact", output,
                      "S2 must lose subtractions under contention:\n" + output)

    def test_regression_s3_null_loser_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w185-s3-") as tmp:
            overlay = self._compile_overlay(
                "Weak.java", _s3_prefixed(self.weak_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W185ConcurrentAtomicDriver", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S3 overlay must fail:\n" + output)
        self.assertIn("FAIL weak-second-dummy", output,
                      "S3 must publish a bare null to losers:\n" + output)

    def test_regression_fixed_tree_green(self) -> None:
        for main, needle in (
                ("ghcjvm.rts.AtomicNandCheck", "atomic-nand-checks 86"),
                ("ghcjvm.rts.AddrPointerAtomicCheck", "addrpointeratomic-rts-checks 96"),
                ("ghcjvm.rts.AllocationCounterCheck", "ok AllocationCounterCheck 71"),
                ("ghcjvm.rts.ArrAllocLimitClusterCheck", "arr-alloc-limit-cluster-cases 46"),
                ("ghcjvm.rts.W185ConcurrentAtomicDriver", "w185-driver-cases ")):
            with self.subTest(main=main):
                code, output = self._run_main(main)
                self.assertEqual(code, 0, "fixed tree must pass %s:\n%s" % (main, output))
                self.assertIn(needle, output,
                              "fixed tree %s missing summary:\n%s" % (main, output))

    # ---- positive (+) ----

    def _nand_output(self) -> str:
        code, output = self._run_main("ghcjvm.rts.AtomicNandCheck")
        self.assertEqual(code, 0, "positive: NAND harness failed:\n" + output)
        return output

    def _driver_output(self) -> str:
        code, output = self._run_main("ghcjvm.rts.W185ConcurrentAtomicDriver")
        self.assertEqual(code, 0, "positive: driver failed:\n" + output)
        return output

    def test_positive_nand_return_old(self) -> None:
        output = self._nand_output()
        for needle in ("ok addr-truth witness",
                       "ok addr-loss returns live witness",
                       "ok array-contention-final-value",
                       "atomic-nand-checks 86"):
            self.assertIn(needle, output, "positive: NAND leg missing: %s\n%s" % (needle, output))

    def test_positive_pointer_return_old(self) -> None:
        output = self._driver_output()
        for needle in ("ok ptr-cas-win-old",
                       "ok ptr-cas-loss-live",
                       "ok ptr-xchg-old",
                       "ok ptr-cas-win-store"):
            self.assertIn(needle, output,
                          "positive: pointer CAS leg missing: %s\n%s" % (needle, output))
        code, out2 = self._run_main("ghcjvm.rts.AddrPointerAtomicCheck")
        self.assertEqual(code, 0, "positive: pointer harness failed:\n" + out2)
        self.assertIn("addrpointeratomic-rts-checks 96", out2)

    def test_positive_limit_transitions(self) -> None:
        output = self._driver_output()
        for needle in ("ok lim-zero-quiet",
                       "ok lim-neg-raise",
                       "ok lim-neg-payload",
                       "ok lim-neg-grace",
                       "ok lim-min-raise",
                       "ok lim-disneg-quiet",
                       "ok lim-reenable-raise",
                       "ok lim-disable-neg-quiet",
                       "ok lim-exact-zero-quiet",
                       "ok lim-onepast-raise",
                       "ok lim-other-raise",
                       "ok lim-other-payload",
                       "ok buf-raise",
                       "ok buf-set-quiet",
                       "ok buf-setneg-raise"):
            self.assertIn(needle, output,
                          "positive: limit leg missing: %s\n%s" % (needle, output))

    def test_positive_alloclimit1_flow(self) -> None:
        code, output = self._run_main("ghcjvm.rts.ArrAllocLimitClusterCheck")
        self.assertEqual(code, 0, "positive: allocLimit flow failed:\n" + output)
        for needle in ("ok alloclimit1:counter-negative",
                       "ok alloclimit1:poll-raises",
                       "ok alloclimit1:payload-is-limit",
                       "ok alloclimit1:grace-reset"):
            self.assertIn(needle, output,
                          "positive: allocLimit1 leg missing: %s\n%s" % (needle, output))

    def test_positive_weak_finalizer_safety(self) -> None:
        output = self._driver_output()
        for needle in ("ok weak-first-win",
                       "ok weak-first-action",
                       "ok weak-unlinked",
                       "ok weak-second-dummy",
                       "ok weak-deref-dummy",
                       "ok weak-noaction-dummy",
                       "ok weak-race-single",
                       "ok weak-race-drained",
                       "ok charge-hammer-exact"):
            self.assertIn(needle, output,
                          "positive: weak leg missing: %s\n%s" % (needle, output))

    def test_positive_green_under_fast_runtime(self) -> None:
        for main, needle in (
                ("ghcjvm.rts.AtomicNandCheck", "atomic-nand-checks 86"),
                ("ghcjvm.rts.W185ConcurrentAtomicDriver", "w185-driver-cases ")):
            with self.subTest(main=main):
                code, output = self._run_main(main, extra_flags=["-Dghcjvm.allowUserFfi=true"])
                self.assertEqual(code, 0, "positive: fastRuntime %s failed:\n%s" % (main, output))
                self.assertIn(needle, output)

    # ---- negative (-) ----

    def test_negative_no_test_name_special_casing(self) -> None:
        for path in (NANDOPS, PTROPS, ALLOCCOUNTER, WEAK):
            text = _code_text(path)
            for needle in ("T7970", "allocLimit1", "allocLimit3", "7970", "conc004"):
                self.assertNotIn(
                    needle, text,
                    "negative: test-name special-casing in %s" % path.name)

    def test_negative_no_broken_shapes(self) -> None:
        self.assertNotIn("    return ~(expected & operand);\n", self.nand_src,
                         "negative: AtomicNandOps returned NEW instead of OLD")
        self.assertNotIn("allocCounter.get() - bytes", self.charge_src,
                         "negative: chargeCurrent reintroduced the split read/write")
        self.assertNotIn("f.r[0] = null;", self.weak_src,
                         "negative: Weak published a bare null to a dead weak")

    def test_negative_atomic_refusals_observed(self) -> None:
        output = self._nand_output()
        for needle in ("ok addr-refuses-null",
                       "ok addr-refuses-readonly",
                       "ok addr-refuses-closed",
                       "ok array-refuses-frozen-heap",
                       "ok array-refuses-negative-index",
                       "ok addr-lifted-exact"):
            self.assertIn(needle, output,
                          "negative: atomic refusal leg missing: %s\n%s" % (needle, output))

    def test_negative_limit_and_weak_refusals_observed(self) -> None:
        code, output = self._run_main("ghcjvm.rts.AllocationCounterCheck")
        self.assertEqual(code, 0, "negative: counter harness failed:\n" + output)
        self.assertIn("ok AllocationCounterCheck 71", output,
                      "negative: refusal Triad (refuse-*/null-fiber) did not pass:\n" + output)
        driver = self._driver_output()
        for needle in ("ok neg-null-fiber-finalize",
                       "ok neg-null-fiber-set",
                       "ok neg-null-addr-cas",
                       "ok weak-nonweak-fault",
                       "ok weak-addc-dead"):
            self.assertIn(needle, driver,
                          "negative: driver refusal leg missing: %s\n%s" % (needle, driver))


if __name__ == "__main__":
    unittest.main()

