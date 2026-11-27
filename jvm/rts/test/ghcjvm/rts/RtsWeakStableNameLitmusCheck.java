// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 38 Slot 6B (Class M): JDK 25 RTS {@code StableName} / {@code Weak} /
 * {@code Finalizer} reachability and JMM stress litmus.
 *
 * <p>Runs in BOTH default and {@code -Dghcjvm.fastRuntime=true} modes with
 * identical verdicts (the mode only changes which inline path retires the
 * operation; every leg below asserts the same semantic outcome either way).
 *
 * <p>INV-QUAL-007 triad: this file is the regression pin (exact leg names
 * below fail before any fix and pass after) plus the positive (+) valid /
 * boundary legs and the negative (-) refusal legs; see
 * {@code tests/foundation/test_rts_weak_stablename_litmus_triad.py}.
 *
 * <ul>
 *   <li>{@code eqStableName#} identity determinism and hash-cons stability
 *       across GC cycles vs {@code mkWeak#}/{@code deRefWeak#} explicit
 *       semantic liveness boundaries: same referent names the same entry
 *       with the same id before and after killing passes; distinct
 *       referents name distinct entries; a stable entry for a key survives
 *       the death of a weak on that same key (INV-HEAP-002: the weak
 *       registry is NON-semantic administrative storage, never a root).</li>
 *   <li>Multi-thread {@code finalizeWeak#} exactly-once execution under a
 *       start-gate race, C-finalizer newest-first ordering, Haskell-action
 *       delivery to exactly one winner, plus a deRef/finalize race coherence
 *       litmus (every concurrent read observes either a live triple or the
 *       dead {@code Weak#DUMMY} sentinel, never a mix, never a bare null,
 *       never a throw) and
 *       {@code touch#} / explicit keepAlive barriers (INV-RTS-004,
 *       INV-HEAP-003: no host weak-reference mechanism is consulted
 *       anywhere).</li>
 *   <li>Fail-closed negative legs: use-after-finalize dereference returns
 *       the canonical sentinel cleanly, null key/value weak construction
 *       refuses, corrupt/released {@code StablePtr} carriers refuse loudly,
 *       and raw closure references stay isolated (INV-HEAP-005).</li>
 * </ul>
 *
 * <p>See Note [Weak StableName Litmus Shapes] for the snapshot shapes each
 * leg roots through the pass.
 */
public final class RtsWeakStableNameLitmusCheck {
  private RtsWeakStableNameLitmusCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  // Note [Weak StableName Litmus Shapes]
  //
  // Every pass leg below freezes one explicit root set through
  // RootSnapshot.Builder (statics for heap roots, addFiber for waiters) and
  // runs WeakTrace.runPass from a BLOCKED parked fiber at a semantic safe
  // point. No java.lang.ref mechanism is consulted anywhere (INV-HEAP-003):
  // liveness is decided only by the RTS semantic pass, and the Weak
  // registry itself is NON-semantic administrative storage (INV-HEAP-002).
  // Stable names live in a separate identity hash-cons table: killing every
  // weak must never disturb a live stable entry.

  private static final Info BOX_INFO =
      Info.constructor("WeakStableNameLitmus.Box", 1, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("WeakStableNameLitmus.Unit", 1, new byte[0]);

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  /** Shared never-entered body for stock callable finalizer actions. */
  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "weak-sn-litmus-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-stablename litmus check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Park a fiber on an empty MVar through the real take path. */
  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  public static void main(String[] args) throws Exception {
    failures = 0;
    String mode = System.getProperty("ghcjvm.fastRuntime", "unset");
    System.out.println("weak-stablename-litmus mode=ghcjvm.fastRuntime:" + mode);
    stableNameIdentity();
    weakLivenessBoundaries();
    finalizeOnceAndOrdering();
    touchBarriers();
    failClosedNegatives();
    if (failures != 0) {
      System.out.println("rts-weak-stablename-litmus-cases FAILED: " + failures);
      System.exit(1);
    }
    System.out.println("rts-weak-stablename-litmus-cases ok");
  }

  // ------------------- eqStableName# identity determinism

  private static void stableNameIdentity() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    Object target = box("sn-target");
    Object n1 = StableTable.makeStableName(target);
    Object n2 = StableTable.makeStableName(target);
    check("sn.same-referent-same-entry",
        n1 == n2 && n1.equals(n2),
        "entries differ for the same referent");
    check("sn.same-entry-same-int",
        StableTable.stableNameToInt(n1) == StableTable.stableNameToInt(n2),
        "int ids differ for one entry");
    check("sn.hash-cons-repeatable",
        n1.hashCode() == n2.hashCode()
            && n1.hashCode() == System.identityHashCode(target),
        "hashCode=" + n1.hashCode());

    Object other = box("sn-other");
    Object n3 = StableTable.makeStableName(other);
    check("sn.distinct-referents-distinct",
        !n1.equals(n3) && n1 != n3
            && StableTable.stableNameToInt(n1) != StableTable.stableNameToInt(n3),
        "entries collide for distinct referents");
    check("sn.eq-reflexive-identity",
        n1.equals(n1) && !n1.equals(other) && !n1.equals(null),
        "equals violates identity semantics");

    // Hash-cons stability across GC cycles: killing passes (which sweep dead
    // weaks) must never disturb a live stable entry.
    long idBefore = StableTable.stableNameToInt(n1);
    Weak.mk(mut, box("sn-cycle-k"), box("sn-cycle-v"), act());
    RootSnapshot empty = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult cycled = WeakTrace.runPass(parked, empty);
    Object n1Again = StableTable.makeStableName(target);
    check("sn.hash-cons-stable-across-gc",
        !cycled.aborted && n1Again == n1
            && StableTable.stableNameToInt(n1Again) == idBefore,
        "aborted=" + cycled.aborted + " id=" + idBefore);
    check("sn.weak-death-keeps-stable-entry",
        Weak.registrySize() == 0
            && StableTable.makeStableName(other) == n3,
        "registry=" + Weak.registrySize());
    Weak.resetForTest();
  }

  // ------------------- mkWeak# / deRefWeak# explicit liveness boundaries

  private static void weakLivenessBoundaries() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    // Rooted key: the weak stays live with a live dereference.
    Object key = box("sn-bound-k");
    Object value = box("sn-bound-v");
    Weak.mk(mut, key, value, act());
    Weak live = (Weak) mut.r[0];
    RootSnapshot rooted =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(key)).build();
    WeakTrace.PassResult rootedPass = WeakTrace.runPass(parked, rooted);
    check("weak.rooted-key-live-deref",
        !rootedPass.aborted && rootedPass.deaths == 0
            && Weak.deRef(probe, live) == Abi.RETURN && probe.w[0] == 1
            && probe.r[0] == value,
        "aborted=" + rootedPass.aborted + " w0=" + probe.w[0]);

    // Registry membership alone retains nothing (INV-HEAP-002): with no
    // roots the weak dies even though the wrapper is still registered.
    RootSnapshot empty = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, empty);
    check("weak.registry-nonsemantic-unrooted-dies",
        !dead.aborted && dead.deaths == 1,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths);
    check("weak.unrooted-deref-sentinel",
        Weak.deRef(probe, live) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY && probe.r[0] != null,
        "w0=" + probe.w[0]);
    check("weak.holder-cleared-no-raw-leak",
        live.key() == null && live.value() == null && live.action() == null,
        "triple retained after death");

    // A stable entry for the same key object survives the weak's death:
    // naming is pinned, liveness is explicit (INV-HEAP-002 boundary).
    Weak.resetForTest();
    Object shared = box("sn-shared");
    Object named = StableTable.makeStableName(shared);
    long namedId = StableTable.stableNameToInt(named);
    Weak.mk(mut, shared, box("sn-shared-v"), act());
    Weak onShared = (Weak) mut.r[0];
    WeakTrace.PassResult kill =
        WeakTrace.runPass(parked, new RootSnapshot.Builder().addFiber(parked).build());
    check("weak.stable-name-survives-weak-death",
        !kill.aborted && kill.deaths == 1
            && StableTable.makeStableName(shared) == named
            && StableTable.stableNameToInt(named) == namedId
            && Weak.deRef(probe, onShared) == Abi.RETURN && probe.w[0] == 0,
        "aborted=" + kill.aborted + " deaths=" + kill.deaths);
    Weak.resetForTest();
  }

  // ------------------- finalizeWeak# exactly-once + ordering (JMM stress)

  private static void finalizeOnceAndOrdering() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    // Start-gate race: N threads finalize the same weak; exactly one wins
    // the Haskell action, every loser reports dead + sentinel, nothing
    // throws (single VarHandle LIVE -> DEAD claim, INV-RTS-004).
    Object finAction = act();
    Weak.mk(mut, box("fin-race-k"), box("fin-race-v"), finAction);
    Weak raced = (Weak) mut.r[0];
    int lanes = 8;
    CountDownLatch ready = new CountDownLatch(lanes);
    CountDownLatch fire = new CountDownLatch(1);
    AtomicInteger winners = new AtomicInteger(0);
    AtomicInteger losers = new AtomicInteger(0);
    AtomicReference<String> raceFault = new AtomicReference<>(null);
    List<Thread> threads = new ArrayList<>();
    for (int i = 0; i < lanes; i++) {
      Thread t = new Thread(() -> {
        Fiber f = fresh();
        ready.countDown();
        try {
          fire.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        try {
          int st = Weak.finalizeExplicit(f, raced);
          if (st == Abi.RETURN && f.w[0] == 1 && f.r[0] == finAction) {
            winners.incrementAndGet();
          } else if (st == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY) {
            losers.incrementAndGet();
          } else {
            raceFault.compareAndSet(null, "status=" + st + " w0=" + f.w[0]);
          }
        } catch (Throwable th) {
          raceFault.compareAndSet(null, th.toString());
        }
      });
      threads.add(t);
      t.start();
    }
    ready.await();
    fire.countDown();
    for (Thread t : threads) {
      t.join(30000);
    }
    check("fin.exactly-once-races",
        raceFault.get() == null && winners.get() == 1 && losers.get() == lanes - 1,
        "fault=" + raceFault.get() + " winners=" + winners.get()
            + " losers=" + losers.get());
    Fiber probe = fresh();
    check("fin.winner-swept",
        Weak.registrySize() == 0
            && Weak.deRef(probe, raced) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY,
        "registry=" + Weak.registrySize());

    // C-finalizer newest-first ordering through the frozen death record:
    // attach pool-release first, backtrace-free second; the pass freezes
    // them newest-first (exception-safe: the order is fixed at claim).
    Weak.resetForTest();
    Addr pool = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    Addr arg = Addr.nullAddr();
    Weak.mk(mut, box("fin-ord-k"), box("fin-ord-v"), act());
    Weak ordered = (Weak) mut.r[0];
    check("fin.attach-first",
        Weak.addC(mut, pool, arg, 0L, arg, ordered) == Abi.RETURN && mut.w[0] == 1,
        "w0=" + mut.w[0]);
    check("fin.attach-second",
        Weak.addC(mut, free, arg, 0L, arg, ordered) == Abi.RETURN && mut.w[0] == 1,
        "w0=" + mut.w[0]);
    WeakTrace.PassResult ordPass =
        WeakTrace.runPass(parked, new RootSnapshot.Builder().addFiber(parked).build());
    boolean orderOk = !ordPass.aborted && ordPass.deaths == 1
        && ordPass.deathRecords.size() == 1
        && ordPass.deathRecords.get(0).cFinalizers.size() == 2
        && ordPass.deathRecords.get(0).cFinalizers.get(0).fp == free
        && ordPass.deathRecords.get(0).cFinalizers.get(1).fp == pool;
    check("fin.c-newest-first-order", orderOk,
        "aborted=" + ordPass.aborted + " deaths=" + ordPass.deaths);
    check("fin.haskell-action-delivered-once",
        !ordPass.aborted && ordPass.deathRecords.size() == 1
            && ordPass.deathRecords.get(0).action != null
            && ordPass.deathRecords.get(0).weak == ordered,
        "action missing from death record");

    // deRef/finalize race coherence litmus: concurrent readers observe only
    // whole states — live flag with the value, or dead flag with the
    // sentinel — never a mix, never a bare null, never a throw.
    Weak.resetForTest();
    Object raceValue = box("fin-cohere-v");
    Weak.mk(mut, box("fin-cohere-k"), raceValue, act());
    Weak coherent = (Weak) mut.r[0];
    AtomicBoolean done = new AtomicBoolean(false);
    AtomicReference<String> incoherent = new AtomicReference<>(null);
    List<Thread> readers = new ArrayList<>();
    for (int i = 0; i < 4; i++) {
      Thread t = new Thread(() -> {
        Fiber f = fresh();
        while (!done.get()) {
          try {
            int st = Weak.deRef(f, coherent);
            if (st != Abi.RETURN) {
              incoherent.compareAndSet(null, "status=" + st);
              return;
            }
            boolean liveShape = f.w[0] == 1 && f.r[0] == raceValue;
            boolean deadShape = f.w[0] == 0 && f.r[0] == Weak.DUMMY && f.r[0] != null;
            if (!liveShape && !deadShape) {
              incoherent.compareAndSet(null, "w0=" + f.w[0] + " r0=" + f.r[0]);
              return;
            }
          } catch (Throwable th) {
            incoherent.compareAndSet(null, th.toString());
            return;
          }
        }
      });
      readers.add(t);
      t.start();
    }
    Thread.sleep(5);
    int finSt = Weak.finalizeExplicit(mut, coherent);
    done.set(true);
    for (Thread t : readers) {
      t.join(30000);
    }
    check("fin.deref-finalize-race-coherent",
        finSt == Abi.RETURN && incoherent.get() == null,
        "fault=" + incoherent.get());
    Weak.resetForTest();
  }

  // ------------------- touch# / keepAlive barriers

  private static void touchBarriers() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    // A null edge is a silent no-op that never throws and never runs code.
    boolean nullOk;
    try {
      Thunk.touch(null);
      nullOk = true;
    } catch (Throwable th) {
      nullOk = false;
    }
    check("touch.null-noop", nullOk, "touch(null) threw");

    // touch# fence mid-call: the key stays strongly reachable through the
    // rooted pass and the weak stays live with a live dereference.
    Object key = box("touch-k");
    Object value = box("touch-v");
    Weak.mk(mut, key, value, act());
    Weak fenced = (Weak) mut.r[0];
    Thunk.touch(key);
    RootSnapshot rooted =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(key)).build();
    WeakTrace.PassResult fencedPass = WeakTrace.runPass(parked, rooted);
    Thunk.touch(key);
    Thunk.touch(value);
    check("touch.rooted-survives",
        !fencedPass.aborted && fencedPass.deaths == 0
            && Weak.deRef(probe, fenced) == Abi.RETURN && probe.w[0] == 1
            && probe.r[0] == value,
        "aborted=" + fencedPass.aborted + " w0=" + probe.w[0]);

    // Explicit keepAlive: a strong holder plus the fence keeps the value
    // usable after the pass completes.
    List<Object> keepAlive = new ArrayList<>();
    keepAlive.add(value);
    Thunk.touch(keepAlive);
    check("touch.keepalive-uses-value",
        keepAlive.get(0) == value && probe.r[0] == value,
        "keepAlive holder lost the value");
    Weak.resetForTest();
  }

  // ------------------- Fail-closed negative legs

  private static void failClosedNegatives() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    // Use-after-finalize dereference: clean dead + sentinel, no throw,
    // never a bare null (INV-HEAP-005: no raw leak of the dead graph).
    Weak.mk(mut, box("neg-uaf-k"), box("neg-uaf-v"), act());
    Weak finalized = (Weak) mut.r[0];
    check("neg.finalize-wins-action",
        Weak.finalizeExplicit(mut, finalized) == Abi.RETURN && mut.w[0] == 1
            && mut.r[0] != null && mut.r[0] != Weak.DUMMY,
        "w0=" + mut.w[0]);
    boolean uafClean;
    try {
      int st = Weak.deRef(probe, finalized);
      uafClean = st == Abi.RETURN && probe.w[0] == 0
          && probe.r[0] == Weak.DUMMY && probe.r[0] != null;
    } catch (Throwable th) {
      uafClean = false;
    }
    check("neg.use-after-finalize-deref-clean", uafClean, "w0=" + probe.w[0]);
    check("neg.double-finalize-refuses",
        Weak.finalizeExplicit(mut, finalized) == Abi.RETURN && mut.w[0] == 0
            && mut.r[0] == Weak.DUMMY,
        "w0=" + mut.w[0]);

    // Null key/value weak construction refuses (explicit liveness needs an
    // explicit heap key and value).
    check("neg.null-key-refuses",
        Weak.mk(mut, null, box("v"), act()) == Abi.FAULT,
        "accepted a null weak key");
    check("neg.null-value-refuses",
        Weak.mk(mut, box("k"), null, act()) == Abi.FAULT,
        "accepted a null weak value");
    check("neg.null-nofinalizer-refuses",
        Weak.mkNoFinalizer(mut, null, box("v")) == Abi.FAULT,
        "accepted a null no-finalizer key");

    // Raw non-heap references are isolated: a JDK string is not a guest
    // heap object and can never become a weak key (INV-HEAP-005).
    check("neg.non-heap-key-refuses",
        Weak.mk(mut, "not-a-heap-object", box("v"), act()) == Abi.FAULT,
        "accepted a raw JDK reference as a weak key");
    check("neg.registry-untouched", Weak.registrySize() == 0,
        "size=" + Weak.registrySize());

    // Corrupt StablePtr carriers refuse loudly (never a silent misread).
    boolean corruptRefused = false;
    try {
      StablePtrOps.deRef(box("not-a-stableptr"));
    } catch (IllegalStateException e) {
      corruptRefused = true;
    }
    check("neg.corrupt-stableptr-deref-refuses", corruptRefused,
        "dereferenced a non-StablePtr carrier");
    boolean nullCarrierRefused = false;
    try {
      StablePtrOps.deRef(null);
    } catch (IllegalStateException e) {
      nullCarrierRefused = true;
    }
    check("neg.null-stableptr-deref-refuses", nullCarrierRefused,
        "dereferenced a null carrier");
    boolean nullMakeRefused = false;
    try {
      StablePtrOps.make(null);
    } catch (IllegalStateException e) {
      nullMakeRefused = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("neg.make-stableptr-null-refuses", nullMakeRefused,
        "made a StablePtr over a null payload");

    // Released StablePtr: free then dereference refuses loudly (stale id),
    // and double free refuses (no silent double-free).
    Object payload = box("stable-payload");
    Object carrier = StablePtrOps.make(payload);
    check("neg.stableptr-deref-live",
        StablePtrOps.deRef(carrier) == payload, "live carrier misread");
    Object sibling = StablePtrOps.make(payload);
    check("neg.stableptr-identity-not-payload",
        StablePtrOps.equal(carrier, carrier) == 1L
            && StablePtrOps.equal(carrier, sibling) == 0L,
        "equal compared payloads instead of carrier identity");
    StablePtrOps.free(carrier);
    boolean releasedRefused = false;
    try {
      StablePtrOps.deRef(carrier);
    } catch (IllegalStateException e) {
      releasedRefused = true;
    }
    check("neg.released-stableptr-deref-refuses", releasedRefused,
        "dereferenced a released StablePtr");
    boolean doubleFreeRefused = false;
    try {
      StablePtrOps.free(carrier);
    } catch (IllegalStateException e) {
      doubleFreeRefused = true;
    }
    check("neg.double-free-refuses", doubleFreeRefused, "double free went silent");
    StablePtrOps.free(sibling);

    // Post-GC stale dereference: a collected weak never yields its value
    // or a bare null — always w0=0 plus the canonical sentinel.
    Weak.mk(mut, box("stale-k"), box("stale-v"), act());
    Weak stale = (Weak) mut.r[0];
    RootSnapshot empty = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult collected = WeakTrace.runPass(parked, empty);
    check("neg.gc-collects", !collected.aborted && collected.deaths == 1,
        "deaths=" + collected.deaths);
    check("neg.stale-deref-sentinel",
        Weak.deRef(probe, stale) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY && probe.r[0] != null,
        "w0=" + probe.w[0]);
    Weak.resetForTest();
  }
}
