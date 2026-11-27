// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Batch 31 Slot 6A (Class M): RTS weak references, finalizers, stable names,
 * and blocked-indefinitely litmus.
 *
 * <p>Runs in BOTH default and {@code -Dghcjvm.fastRuntime=true} modes with
 * identical verdicts (the mode only changes which inline path retires the
 * operation; every leg below asserts the same semantic outcome either way).
 *
 * <p>INV-QUAL-007 triad: this file is the regression pin (exact leg names
 * below fail before any fix and pass after) plus the positive (+) valid /
 * boundary legs and the negative (-) refusal legs; see
 * {@code tests/foundation/test_rts_weak_finalizer_litmus_triad.py}.
 *
 * <ul>
 *   <li>Haskell semantic {@code Weak} key reachability vs collection:
 *       a rooted key keeps the weak live ({@code deRef} reports live plus
 *       the value); an unrooted key dies exactly once with its Haskell
 *       finalizer action frozen in the {@link WeakTrace.Death} record, the
 *       holder triple cleared (no retained raw closure refs), the {@link
 *       Weak#DUMMY} sentinel on post-GC dereference (never a bare null),
 *       and multi-weak deaths delivered in registry order
 *       (INV-HEAP-002/003).</li>
 *   <li>Ephemeron key -&gt; value chains: a value that references its key
 *       cyclically does NOT retain the key on its own (the unrooted cycle
 *       dies instead of living forever); an independently rooted value
 *       stays usable and transitively keeps its key, and key-rooted shapes
 *       stay live with the value traced.</li>
 *   <li>{@code BlockedIndefinitelyOnMVar} / {@code BlockedIndefinitelyOnSTM}:
 *       a parked waiter whose {@code MVar}/{@code TVar} loses every live
 *       reference is semantically unretained by the pass (the
 *       blocked-indefinitely candidate), while a waiter on a still-rooted
 *       cell stays retained and unblocked.</li>
 *   <li>Stable names: same referent names the same entry (same id),
 *       distinct referents name distinct entries, and ill-typed or null
 *       inputs fail closed.</li>
 *   <li>Negative fail-closed legs: bogus weak-key registration, bogus
 *       finalizer actions, non-weak {@code deRef}/{@code addC}/
 *       {@code finalize}, double finalization, dead-weak C attach, and
 *       post-GC stale dereference.</li>
 * </ul>
 *
 * <p>See Note [Weak Litmus Reachability Shapes] for the snapshot shapes each
 * leg roots through the pass.
 */
public final class RtsWeakFinalizerLitmusCheck {
  private RtsWeakFinalizerLitmusCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  // Note [Weak Litmus Reachability Shapes]
  //
  // Every pass leg below freezes one explicit root set through
  // RootSnapshot.Builder (statics for heap roots, addFiber for waiters) and
  // runs WeakTrace.runPass from a BLOCKED parked fiber at a semantic safe
  // point. No java.lang.ref mechanism is consulted anywhere (INV-HEAP-003):
  // liveness is decided only by the RTS semantic pass, and the Weak
  // registry itself is NON-semantic administrative storage (INV-HEAP-002).

  private static final Info BOX_INFO =
      Info.constructor("WeakLitmus.Box", 1, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("WeakLitmus.Unit", 1, new byte[0]);

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Con unit() {
    return new Con.C0(UNIT_INFO);
  }

  /** Shared never-entered body for stock callable finalizer actions. */
  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "weak-litmus-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static final class FailCode extends Code {
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return f.fault("entered during weak-finalizer litmus check");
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

  /** Park a fiber in STM retry over one TVar through the real finish path. */
  private static Fiber parkOnStm(TVar t) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    StmTxn txn = new StmTxn(new ArrayList<>());
    txn.read(t);
    StmTxn.Outcome out = txn.finish(f, true);
    if (out != StmTxn.Outcome.RETRY || f.state != FiberState.BLOCKED) {
      throw new AssertionError("stm park setup outcome=" + out + " state=" + f.state);
    }
    return f;
  }

  public static void main(String[] args) throws Exception {
    failures = 0;
    String mode = System.getProperty("ghcjvm.fastRuntime", "unset");
    System.out.println("weak-finalizer-litmus mode=ghcjvm.fastRuntime:" + mode);
    weakKeyReachabilityAndFinalizerOrder();
    ephemeronCycles();
    blockedIndefinitelyOnMVar();
    blockedIndefinitelyOnStm();
    stableNames();
    failClosedNegatives();
    if (failures != 0) {
      System.out.println("rts-weak-finalizer-litmus-cases FAILED: " + failures);
      System.exit(1);
    }
    System.out.println("rts-weak-finalizer-litmus-cases ok");
  }

  // ------------------- Weak key reachability + ordered finalizer firing

  private static void weakKeyReachabilityAndFinalizerOrder() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    Object k = box("litmus-k");
    Object v = box("litmus-v");
    Object action = act();
    Weak.mk(mut, k, v, action);
    Weak w = (Weak) mut.r[0];

    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("weak.live-key-survives",
        !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths);
    Fiber probe = fresh();
    check("weak.live-deref",
        Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == v,
        "w0=" + probe.w[0]);

    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("weak.dead-key-dies",
        !dead.aborted && dead.deaths == 1,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths);
    boolean recordOk = dead.deathRecords.size() == 1
        && dead.deathRecords.get(0).key == k
        && dead.deathRecords.get(0).value == v
        && dead.deathRecords.get(0).action == action;
    check("weak.death-freezes-triple", recordOk,
        "records=" + dead.deathRecords.size());
    check("weak.holder-cleared-no-raw-leak",
        w.key() == null && w.value() == null && w.action() == null,
        "key=" + w.key() + " value=" + w.value() + " action=" + w.action());
    check("weak.post-gc-deref-dummy",
        Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 0 && probe.r[0] == Weak.DUMMY,
        "w0=" + probe.w[0] + " r0=" + probe.r[0]);
    check("weak.swept", Weak.registrySize() == 0, "size=" + Weak.registrySize());

    // Ordered Haskell finalizer firing: two deaths in one pass arrive in
    // registry (creation) order with each action delivered exactly once.
    Weak.resetForTest();
    Object k1 = box("ord-k1");
    Object k2 = box("ord-k2");
    Object a1 = act();
    Object a2 = act();
    Weak.mk(mut, k1, box("ord-v1"), a1);
    Weak first = (Weak) mut.r[0];
    Weak.mk(mut, k2, box("ord-v2"), a2);
    Weak second = (Weak) mut.r[0];
    RootSnapshot bothDeadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult both = WeakTrace.runPass(parked, bothDeadSnap);
    boolean ordered = !both.aborted && both.deaths == 2
        && both.deathRecords.size() == 2
        && both.deathRecords.get(0).weak == first
        && both.deathRecords.get(1).weak == second
        && both.deathRecords.get(0).action == a1
        && both.deathRecords.get(1).action == a2;
    check("weak.ordered-finalizer-firing", ordered,
        "aborted=" + both.aborted + " deaths=" + both.deaths);
    check("weak.ordered-swept", Weak.registrySize() == 0, "size=" + Weak.registrySize());
    Weak.resetForTest();
  }

  // ------------------- Ephemeron key->value chains

  private static void ephemeronCycles() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();

    // value references key cyclically (MutVar pair): with no roots the weak
    // still dies — the value->key edge is ephemeron-conditioned, never
    // a strong edge that retains the key artificially.
    MutVar ka = new MutVar(null);
    MutVar va = new MutVar(null);
    ka.write(va);
    va.write(ka);
    Object action = act();
    Weak.mk(mut, ka, va, action);
    Weak cyc = (Weak) mut.r[0];
    RootSnapshot unrooted = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult unrootedPass = WeakTrace.runPass(parked, unrooted);
    check("eph.cycle-unrooted-dies",
        !unrootedPass.aborted && unrootedPass.deaths == 1,
        "aborted=" + unrootedPass.aborted + " deaths=" + unrootedPass.deaths);

    // Value-only root: an independently reachable value stays usable and
    // transitively keeps its key (standard ephemeron behavior) — the weak
    // stays live with a live dereference.
    Weak.resetForTest();
    MutVar ka2 = new MutVar(null);
    MutVar va2 = new MutVar(null);
    ka2.write(va2);
    va2.write(ka2);
    Weak.mk(mut, ka2, va2, act());
    Weak cyc2 = (Weak) mut.r[0];
    RootSnapshot valueOnly =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(va2)).build();
    WeakTrace.PassResult valueOnlyPass = WeakTrace.runPass(parked, valueOnly);
    check("eph.value-only-root-lives",
        !valueOnlyPass.aborted && valueOnlyPass.deaths == 0,
        "aborted=" + valueOnlyPass.aborted + " deaths=" + valueOnlyPass.deaths);
    check("eph.value-only-deref",
        Weak.deRef(probe, cyc2) == Abi.RETURN && probe.w[0] == 1
            && probe.r[0] == va2,
        "w0=" + probe.w[0]);

    // Key-rooted shape stays live: the value is traced while the key is
    // marked (key-conditioned activation, not value retention).
    Weak.resetForTest();
    MutVar ka3 = new MutVar(null);
    MutVar va3 = new MutVar(null);
    ka3.write(va3);
    va3.write(ka3);
    Weak.mk(mut, ka3, va3, act());
    Weak cyc3 = (Weak) mut.r[0];
    RootSnapshot keyRooted =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(ka3)).build();
    WeakTrace.PassResult keyPass = WeakTrace.runPass(parked, keyRooted);
    check("eph.key-rooted-lives",
        !keyPass.aborted && keyPass.deaths == 0
            && Weak.deRef(probe, cyc3) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + keyPass.aborted + " deaths=" + keyPass.deaths + " w0=" + probe.w[0]);
    Weak.resetForTest();
  }

  // ------------------- BlockedIndefinitelyOnMVar

  private static void blockedIndefinitelyOnMVar() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();

    // Live-referenced waiter: its MVar stays rooted, so the pass retains
    // the waiter and the key it holds stays live.
    MVar live = new MVar();
    Fiber waiter = parkOn(live);
    if (!waiter.reserve(0, 1)) {
      throw new AssertionError("waiter stack setup");
    }
    Object held = box("mvar-held");
    waiter.pushR(held);
    Weak.mk(mut, held, box("mvar-v"), act());
    Weak w = (Weak) mut.r[0];
    RootSnapshot rooted =
        new RootSnapshot.Builder().addFiber(waiter).statics(List.of(live)).build();
    check("mvar.park-class",
        rooted.fibers().get(0).park == RootSnapshot.ParkClass.CONDITIONAL,
        String.valueOf(rooted.fibers().get(0).park));
    WeakTrace.PassResult rootedPass = WeakTrace.runPass(waiter, rooted);
    boolean[] rootedFlags = rootedPass.censusRetainedCopy();
    check("mvar.live-waiter-retained",
        !rootedPass.aborted && rootedPass.deaths == 0
            && rootedFlags != null && rootedFlags.length == 1 && rootedFlags[0],
        "aborted=" + rootedPass.aborted + " deaths=" + rootedPass.deaths);

    // Unreachable waiter: with every live reference to the MVar gone, the
    // pass retains neither the cell nor the waiter — the
    // BlockedIndefinitelyOnMVar candidate — while the key it held dies.
    MVar cold = new MVar();
    Fiber stranded = parkOn(cold);
    if (!stranded.reserve(0, 1)) {
      throw new AssertionError("stranded stack setup");
    }
    Object lost = box("mvar-lost");
    stranded.pushR(lost);
    Weak.resetForTest();
    Weak.mk(mut, lost, box("mvar-lv"), act());
    Weak wl = (Weak) mut.r[0];
    RootSnapshot coldSnap = new RootSnapshot.Builder().addFiber(stranded).build();
    WeakTrace.PassResult coldPass = WeakTrace.runPass(stranded, coldSnap);
    boolean[] coldFlags = coldPass.censusRetainedCopy();
    check("mvar.stranded-waiter-unretained",
        !coldPass.aborted && coldFlags != null && coldFlags.length == 1 && !coldFlags[0],
        "aborted=" + coldPass.aborted);
    check("mvar.stranded-key-dies",
        !coldPass.aborted && coldPass.deaths == 1
            && Weak.deRef(mut, wl) == Abi.RETURN && mut.w[0] == 0,
        "deaths=" + coldPass.deaths + " w0=" + mut.w[0]);
    Weak.resetForTest();
  }

  // ------------------- BlockedIndefinitelyOnSTM

  private static void blockedIndefinitelyOnStm() throws Exception {
    Weak.resetForTest();

    // Live-referenced retry waiter: the TVar stays rooted, so the pass
    // retains the waiter.
    TVar watched = new TVar(box("stm-v0"), new ArrayList<>());
    Fiber retryer = parkOnStm(watched);
    RootSnapshot rooted =
        new RootSnapshot.Builder().addFiber(retryer).statics(List.of(watched)).build();
    WeakTrace.PassResult rootedPass = WeakTrace.runPass(retryer, rooted);
    boolean[] rootedFlags = rootedPass.censusRetainedCopy();
    check("stm.live-waiter-retained",
        !rootedPass.aborted && rootedPass.deaths == 0
            && rootedFlags != null && rootedFlags.length == 1 && rootedFlags[0],
        "aborted=" + rootedPass.aborted + " deaths=" + rootedPass.deaths);

    // Unreachable retry waiter: with every live reference to the TVar gone,
    // the pass retains neither the cell nor the waiter — the
    // BlockedIndefinitelyOnSTM candidate.
    TVar orphan = new TVar(box("stm-ov0"), new ArrayList<>());
    Fiber stranded = parkOnStm(orphan);
    RootSnapshot coldSnap = new RootSnapshot.Builder().addFiber(stranded).build();
    WeakTrace.PassResult coldPass = WeakTrace.runPass(stranded, coldSnap);
    boolean[] coldFlags = coldPass.censusRetainedCopy();
    check("stm.stranded-waiter-unretained",
        !coldPass.aborted && coldFlags != null && coldFlags.length == 1 && !coldFlags[0],
        "aborted=" + coldPass.aborted);
    Weak.resetForTest();
  }

  // ------------------- Stable names

  private static void stableNames() {
    Object target = box("stable-target");
    StableTable.StableName n1 =
        (StableTable.StableName) StableTable.makeStableName(target);
    StableTable.StableName n2 =
        (StableTable.StableName) StableTable.makeStableName(target);
    check("stable.same-referent-same-entry",
        n1.equals(n2) && n1 == n2
            && StableTable.stableNameToInt(n1) == StableTable.stableNameToInt(n2),
        "n1=" + n1.id + " n2=" + n2.id);
    Object other = box("stable-other");
    StableTable.StableName n3 =
        (StableTable.StableName) StableTable.makeStableName(other);
    check("stable.distinct-referents-distinct",
        !n1.equals(n3) && StableTable.stableNameToInt(n1) != StableTable.stableNameToInt(n3),
        "n1=" + n1.id + " n3=" + n3.id);
    boolean refusedNonName = false;
    try {
      StableTable.stableNameToInt(box("not-a-name"));
    } catch (IllegalStateException e) {
      refusedNonName = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("stable.non-name-refuses", refusedNonName, "accepted a non-StableName");
    boolean refusedNull = false;
    try {
      StableTable.makeStableName(null);
    } catch (IllegalStateException e) {
      refusedNull = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("stable.null-refuses", refusedNull, "accepted a null referent");
  }

  // ------------------- Negative fail-closed legs

  private static void failClosedNegatives() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();

    // Bogus weak-key registration: non-heap keys, null lanes, and
    // non-callable (data) finalizer actions all fault before insertion.
    check("neg.non-heap-key-refuses",
        Weak.mk(mut, "not-a-heap-object", box("v"), act()) == Abi.FAULT,
        "accepted a JDK string key");
    check("neg.null-key-refuses",
        Weak.mk(mut, null, box("v"), act()) == Abi.FAULT, "accepted a null key");
    check("neg.null-value-refuses",
        Weak.mk(mut, box("k"), null, act()) == Abi.FAULT, "accepted a null value");
    check("neg.data-action-refuses",
        Weak.mk(mut, box("k"), box("v"), box("data-is-not-callable")) == Abi.FAULT,
        "accepted a Con finalizer action");
    check("neg.no-finalizer-non-heap-refuses",
        Weak.mkNoFinalizer(mut, new Object(), box("v")) == Abi.FAULT,
        "accepted a plain-Object key");
    check("neg.registry-untouched", Weak.registrySize() == 0,
        "size=" + Weak.registrySize());
    check("neg.non-weak-deref-refuses",
        Weak.deRef(mut, box("not-a-weak")) == Abi.FAULT, "dereferenced a non-Weak");
    check("neg.non-weak-addc-refuses",
        Weak.addC(mut, LibdwDisabled.poolReleaseAddress(), Addr.nullAddr(), 0L,
            Addr.nullAddr(), box("not-a-weak"))
            == Abi.FAULT,
        "attached to a non-Weak");
    check("neg.non-weak-finalize-refuses",
        Weak.finalizeExplicit(mut, box("not-a-weak")) == Abi.FAULT,
        "finalized a non-Weak");

    // Double finalization: the single claim winner reports the action;
    // the loser (and every later call) reports dead with the sentinel.
    Object finAction = act();
    Weak.mk(mut, box("fin-k"), box("fin-v"), finAction);
    Weak fin = (Weak) mut.r[0];
    int first = Weak.finalizeExplicit(mut, fin);
    boolean firstWins = first == Abi.RETURN && mut.w[0] == 1 && mut.r[0] == finAction
        && mut.r[0] != Weak.DUMMY;
    check("neg.first-finalize-wins", firstWins, "status=" + first + " w0=" + mut.w[0]);
    int second = Weak.finalizeExplicit(mut, fin);
    check("neg.double-finalize-refuses",
        second == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY,
        "status=" + second + " w0=" + mut.w[0]);

    // Dead-weak C attach reports zero without prepending.
    check("neg.dead-addc-reports-zero",
        Weak.addC(mut, LibdwDisabled.poolReleaseAddress(), Addr.nullAddr(), 0L,
            Addr.nullAddr(), fin)
            == Abi.RETURN
            && mut.w[0] == 0,
        "w0=" + mut.w[0]);

    // Post-GC stale dereference: a collected weak never yields its value
    // or a bare null — always w0=0 plus the canonical sentinel.
    Weak.mk(mut, box("stale-k"), box("stale-v"), act());
    Weak stale = (Weak) mut.r[0];
    RootSnapshot empty = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult collected = WeakTrace.runPass(parked, empty);
    check("neg.gc-collects", !collected.aborted && collected.deaths == 1,
        "deaths=" + collected.deaths);
    int deref = Weak.deRef(probe, stale);
    check("neg.stale-deref-sentinel",
        deref == Abi.RETURN && probe.w[0] == 0 && probe.r[0] == Weak.DUMMY
            && probe.r[0] != null,
        "w0=" + probe.w[0] + " r0=" + probe.r[0]);
    Weak.resetForTest();
  }
}
