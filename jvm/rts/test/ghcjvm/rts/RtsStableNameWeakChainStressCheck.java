// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 43 Slot 6B (Class M): deep {@code mkWeak#} finalizer dependency
 * chains, key survival across closure indirection / blackhole / CAF updates,
 * {@code StableName#} structural hashing consistency, {@code deRefWeak#} vs
 * finalizer-drain race linearization, and G1/Parallel GC stress
 * (INV-HEAP-002, INV-HEAP-003, INV-RTS-004).
 *
 * <p>Runs in BOTH default and {@code -Dghcjvm.fastRuntime=true} modes with
 * identical verdicts (the mode only changes which inline path retires the
 * operation; every leg below asserts the same semantic outcome either way).
 * The Makefile additionally runs this check under both G1 and Parallel
 * collectors with {@code -Xverify:all}.
 *
 * <p>INV-QUAL-007 triad: this file is the regression pin (exact leg names
 * below fail before any fix and pass after) plus the positive (+) valid /
 * boundary legs and the negative (-) refusal legs; see
 * {@code tests/foundation/test_rts_weak_chain_stress_triad.py}.
 *
 * <ul>
 *   <li>Multi-hop weak dependency chains ({@code w1 -> v2 (key for w2) ->
 *       ...}): a rooted head keeps the whole chain live; rooting only a
 *       middle key tears down exactly the orphaned prefix while the suffix
 *       stays live; dropping every root reaps the full depth in one pass in
 *       registry (creation) order with every holder triple cleared (no
 *       retained raw closure refs) and the canonical {@link Weak#DUMMY}
 *       sentinel on post-teardown dereference (INV-HEAP-002/003).</li>
 *   <li>{@code finalizeWeak#} idempotence: a manually finalized weak never
 *       delivers its finalizer twice, even when an explicit-finalize storm
 *       races concurrent GC-sweep passes — every action lands exactly once
 *       across the explicit winners and the pass death records
 *       (INV-RTS-004 single {@code LIVE -> DEAD} claim).</li>
 *   <li>Key survival across closure indirection, blackhole replacement, and
 *       CAF updates: a thunk that passes through {@code BLACKHOLE} and is
 *       then published ({@code INDIRECTION}) over the key keeps the weak
 *       live while the thunk (or the payload) is rooted, and dies cleanly
 *       otherwise — no dangling weak key after the update. Same-rooting
 *       through the snapshot {@code cafs} set models the CAF path.</li>
 *   <li>{@code StableName#} structural hashing consistency: same referent
 *       names the same entry with the same id, distinct referents name
 *       distinct entries, {@code hashCode} is the identity hash, an
 *       indirection resolves to its payload's entry, ids survive GC passes,
 *       and a live stable entry survives the death of a weak on the same
 *       key.</li>
 *   <li>{@code deRefWeak#} vs finalizer-drain race linearization: concurrent
 *       readers observe only whole states (live flag with the value, dead
 *       flag with the sentinel — never a mix, never a bare null, never a
 *       throw), and a concurrent explicit-finalize plus pass-drain storm
 *       delivers every action exactly once.</li>
 *   <li>G1/Parallel GC stress: allocation storms plus {@code System.gc()}
 *       between passes never change a verdict — rooted keys stay live,
 *       unrooted chains still die exactly once.</li>
 *   <li>Fail-closed negative (-) legs: double {@code finalizeWeak#} is a
 *       dead-reporting no-op, {@code deRefWeak#} after explicit finalization
 *       reports absent ({@code 0} plus the sentinel), null-key /
 *       null-value / null-finalizer registration refuses, and a
 *       corrupted/non-weak pointer passed to any weak primitive refuses
 *       deterministically.</li>
 * </ul>
 *
 * <p>See Note [Weak Chain Stress Shapes] for the snapshot shapes each leg
 * roots through the pass.
 */
public final class RtsStableNameWeakChainStressCheck {
  private RtsStableNameWeakChainStressCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  // Note [Weak Chain Stress Shapes]
  //
  // Every pass leg below freezes one explicit root set through
  // RootSnapshot.Builder (statics for heap roots, cafs for CAF roots,
  // addFiber for parked waiters) and runs WeakTrace.runPass from a BLOCKED
  // parked fiber at a semantic safe point. No java.lang.ref mechanism is
  // consulted anywhere (INV-HEAP-003): liveness is decided only by the RTS
  // semantic pass, and the Weak registry itself is NON-semantic
  // administrative storage (INV-HEAP-002). Chain links are Con boxes: w_i
  // keys k_i with value k_{i+1}, so each value is the next weak's key.

  private static final Info BOX_INFO =
      Info.constructor("WeakChainStress.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  /**
   * Fresh callable finalizer action per call. A new {@link Info} is allocated
   * for every action because {@link Pap#ofFunction} canonicalizes per entry;
   * sharing one entry would collapse every action to a single object and
   * the exactly-once legs below would prove nothing. Bodies are never
   * entered.
   */
  private static final AtomicInteger ACT_SEQ = new AtomicInteger();

  private static Pap act() {
    int n = ACT_SEQ.incrementAndGet();
    Info fun = Info.blockWithFormal(
        new FailCode(), 0, Abi.FUNCTION, "weak-chain-stress-act" + n, 0, 0, 1, 0, 0);
    return Pap.ofFunction(fun);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-chain stress check");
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
    System.out.println("weak-chain-stress mode=ghcjvm.fastRuntime:" + mode);
    chainTeardown();
    finalizeIdempotence();
    keySurvival();
    stableNameHashing();
    drainRaces();
    gcStorm();
    failClosedNegatives();
    if (failures != 0) {
      System.out.println("rts-weak-chain-stress-cases FAILED: " + failures);
      System.exit(1);
    }
    System.out.println("rts-weak-chain-stress-cases ok");
  }

  // ------------------- Multi-hop weak dependency chains

  private static final class Chain {
    final List<Object> keys;
    final Object end;
    final List<Weak> weaks;
    final List<Object> actions;

    Chain(List<Object> keys, Object end, List<Weak> weaks, List<Object> actions) {
      this.keys = keys;
      this.end = end;
      this.weaks = weaks;
      this.actions = actions;
    }
  }

  /** Build a depth-n chain: w_i keys k_i with value k_{i+1}; w_n values end. */
  private static Chain buildChain(Fiber mut, int depth) {
    List<Object> keys = new ArrayList<>(depth);
    for (int i = 0; i < depth; i++) {
      keys.add(box("chain-k" + i));
    }
    Object end = box("chain-end");
    List<Weak> weaks = new ArrayList<>(depth);
    List<Object> actions = new ArrayList<>(depth);
    for (int i = 0; i < depth; i++) {
      Object value = i + 1 < depth ? keys.get(i + 1) : end;
      Object action = act();
      int st = Weak.mk(mut, keys.get(i), value, action);
      if (st != Abi.RETURN || !(mut.r[0] instanceof Weak)) {
        throw new AssertionError("chain build status=" + st);
      }
      weaks.add((Weak) mut.r[0]);
      actions.add(action);
    }
    return new Chain(keys, end, weaks, actions);
  }

  private static void chainTeardown() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    int depth = 8;

    Chain c = buildChain(mut, depth);
    check("chain.built-depth-8",
        c.weaks.size() == depth && Weak.registrySize() == depth,
        "weaks=" + c.weaks.size() + " registry=" + Weak.registrySize());

    // Head-rooted: the whole dependency chain stays live, no premature
    // finalization while k_0 is live.
    RootSnapshot rooted =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(c.keys.get(0))).build();
    WeakTrace.PassResult livePass = WeakTrace.runPass(parked, rooted);
    check("chain.rooted-all-live",
        !livePass.aborted && livePass.deaths == 0,
        "aborted=" + livePass.aborted + " deaths=" + livePass.deaths);
    boolean allLive = true;
    for (Weak w : c.weaks) {
      allLive &= Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1;
    }
    check("chain.rooted-all-deref-live", allLive, "a rooted link read dead");

    // Partial rooting at k_4: the orphaned prefix w_1..w_3 dies while the
    // suffix stays live — controlled topological teardown.
    RootSnapshot mid =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(c.keys.get(3))).build();
    WeakTrace.PassResult midPass = WeakTrace.runPass(parked, mid);
    check("chain.partial-teardown-3-dead",
        !midPass.aborted && midPass.deaths == 3,
        "aborted=" + midPass.aborted + " deaths=" + midPass.deaths);
    boolean suffixLive = true;
    for (int i = 3; i < depth; i++) {
      suffixLive &= Weak.deRef(probe, c.weaks.get(i)) == Abi.RETURN && probe.w[0] == 1;
    }
    check("chain.partial-survivors-live", suffixLive, "suffix link died early");
    boolean prefixDead = true;
    for (int i = 0; i < 3; i++) {
      prefixDead &= Weak.deRef(probe, c.weaks.get(i)) == Abi.RETURN
          && probe.w[0] == 0 && probe.r[0] == Weak.DUMMY && probe.r[0] != null;
    }
    check("chain.partial-dead-sentinel", prefixDead, "prefix link survived");

    // Drop every root: the full depth reaps in one pass, in registry
    // (creation) order, with every holder triple cleared.
    RootSnapshot empty = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult kill = WeakTrace.runPass(parked, empty);
    check("chain.unrooted-full-teardown",
        !kill.aborted && kill.deaths == depth - 3,
        "aborted=" + kill.aborted + " deaths=" + kill.deaths);
    boolean ordered = !kill.aborted && kill.deathRecords.size() == depth - 3;
    for (int i = 0; ordered && i < kill.deathRecords.size(); i++) {
      ordered &= kill.deathRecords.get(i).weak == c.weaks.get(i + 3)
          && kill.deathRecords.get(i).action == c.actions.get(i + 3);
    }
    check("chain.topological-creation-order", ordered, "death order drifted");
    boolean cleared = true;
    for (int i = 3; i < depth; i++) {
      Weak w = c.weaks.get(i);
      cleared &= w.key() == null && w.value() == null && w.action() == null;
    }
    check("chain.holders-cleared", cleared, "a holder retained the dead graph");
    boolean allSentinel = true;
    for (int i = 3; i < depth; i++) {
      allSentinel &= Weak.deRef(probe, c.weaks.get(i)) == Abi.RETURN
          && probe.w[0] == 0 && probe.r[0] == Weak.DUMMY;
    }
    check("chain.unrooted-deref-sentinel", allSentinel, "a reaped link read live");
    check("chain.swept-empty", Weak.registrySize() == 0,
        "registry=" + Weak.registrySize());
    Weak.resetForTest();
  }

  // ------------------- finalizeWeak# idempotence

  private static void finalizeIdempotence() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    // Manual finalization wins exactly once; the second call is a
    // dead-reporting no-op that never re-delivers the action, even when a
    // GC-sweep pass runs between the two claims.
    Chain c = buildChain(mut, 4);
    Weak victim = c.weaks.get(3);
    Object action = c.actions.get(3);
    int first = Weak.finalizeExplicit(mut, victim);
    check("fin.explicit-wins-once",
        first == Abi.RETURN && mut.w[0] == 1 && mut.r[0] == action,
        "status=" + first + " w0=" + mut.w[0]);
    // A GC-sweep pass between the two claims: the head root keeps the
    // survivors live, the manual death stays swept, nothing is re-claimed.
    RootSnapshot headRooted =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(c.keys.get(0))).build();
    WeakTrace.PassResult swept = WeakTrace.runPass(parked, headRooted);
    check("fin.sweep-skips-manual-dead",
        !swept.aborted && swept.deaths == 0,
        "aborted=" + swept.aborted + " deaths=" + swept.deaths);
    int second = Weak.finalizeExplicit(mut, victim);
    check("fin.second-finalize-dead-noop",
        second == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY
            && mut.r[0] != null,
        "status=" + second + " w0=" + mut.w[0]);
    check("fin.manual-never-redelivered",
        mut.r[0] != action
            && Weak.deRef(probe, victim) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY,
        "manual finalizer ran twice");

    // Explicitly finalize the survivors in reverse dependency order, then
    // sweep: the pass must find nothing left to claim.
    for (int i = 2; i >= 0; i--) {
      if (c.weaks.get(i) == victim) {
        continue;
      }
      int st = Weak.finalizeExplicit(mut, c.weaks.get(i));
      if (st != Abi.RETURN || mut.w[0] != 1 || mut.r[0] != c.actions.get(i)) {
        check("fin.explicit-chain-then-pass-clean", false,
            "reverse finalize lost at " + i + " status=" + st);
        Weak.resetForTest();
        return;
      }
    }
    WeakTrace.PassResult drained =
        WeakTrace.runPass(parked, new RootSnapshot.Builder().addFiber(parked).build());
    check("fin.explicit-chain-then-pass-clean",
        !drained.aborted && drained.deaths == 0 && Weak.registrySize() == 0,
        "aborted=" + drained.aborted + " deaths=" + drained.deaths
            + " registry=" + Weak.registrySize());

    // Concurrent storm: 8 finalizer threads race 2 sweep-pass threads over
    // 32 weaks. Every action lands exactly once across the explicit winners
    // and the pass death records (single LIVE -> DEAD claim, INV-RTS-004).
    Weak.resetForTest();
    int total = 32;
    int lanes = 8;
    List<Weak> all = new ArrayList<>(total);
    List<Object> acts = new ArrayList<>(total);
    for (int i = 0; i < total; i++) {
      Object a = act();
      int st = Weak.mk(mut, box("storm-k" + i), box("storm-v" + i), a);
      if (st != Abi.RETURN) {
        throw new AssertionError("storm build status=" + st);
      }
      all.add((Weak) mut.r[0]);
      acts.add(a);
    }
    Set<Object> delivered =
        Collections.synchronizedSet(Collections.newSetFromMap(new IdentityHashMap<>()));
    AtomicInteger dupes = new AtomicInteger(0);
    AtomicReference<String> fault = new AtomicReference<>(null);
    AtomicBoolean stop = new AtomicBoolean(false);
    CountDownLatch ready = new CountDownLatch(lanes + 2);
    CountDownLatch fire = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int l = 0; l < lanes; l++) {
      final int lane = l;
      Thread t = new Thread(() -> {
        Fiber f = fresh();
        ready.countDown();
        try {
          fire.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        for (int i = lane; i < total; i += lanes) {
          try {
            int st = Weak.finalizeExplicit(f, all.get(i));
            if (st == Abi.RETURN && f.w[0] == 1) {
              if (!delivered.add(f.r[0])) {
                dupes.incrementAndGet();
              }
              if (f.r[0] != acts.get(i)) {
                fault.compareAndSet(null, "wrong action at " + i);
              }
            } else if (!(st == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY)) {
              fault.compareAndSet(null, "bad finalize shape at " + i);
            }
          } catch (Throwable th) {
            fault.compareAndSet(null, th.toString());
          }
        }
      });
      threads.add(t);
      t.start();
    }
    for (int s = 0; s < 2; s++) {
      Thread t = new Thread(() -> {
        ready.countDown();
        try {
          fire.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        while (!stop.get()) {
          try {
            MVar g = new MVar();
            Fiber p = parkOn(g);
            RootSnapshot snap = new RootSnapshot.Builder().addFiber(p).build();
            WeakTrace.PassResult pass = WeakTrace.runPass(p, snap);
            if (!pass.aborted) {
              for (WeakTrace.Death d : pass.deathRecords) {
                if (d.action != null && !delivered.add(d.action)) {
                  dupes.incrementAndGet();
                }
              }
            }
          } catch (Throwable th) {
            fault.compareAndSet(null, th.toString());
            return;
          }
        }
      });
      threads.add(t);
      t.start();
    }
    ready.await();
    fire.countDown();
    for (int i = 0; i < lanes; i++) {
      threads.get(i).join(30000);
    }
    stop.set(true);
    for (int i = lanes; i < threads.size(); i++) {
      threads.get(i).join(30000);
    }
    // Final drain on the main thread for any stragglers.
    for (int i = 0; i < 10 && Weak.registrySize() > 0; i++) {
      WeakTrace.PassResult pass =
          WeakTrace.runPass(parked, new RootSnapshot.Builder().addFiber(parked).build());
      if (!pass.aborted) {
        for (WeakTrace.Death d : pass.deathRecords) {
          if (d.action != null && !delivered.add(d.action)) {
            dupes.incrementAndGet();
          }
        }
      }
    }
    check("fin.concurrent-sweep-exactly-once",
        fault.get() == null && dupes.get() == 0 && delivered.size() == total,
        "fault=" + fault.get() + " dupes=" + dupes.get()
            + " delivered=" + delivered.size());
    check("fin.concurrent-registry-empty", Weak.registrySize() == 0,
        "registry=" + Weak.registrySize());
    Weak.resetForTest();
  }

  // ------------------- Key survival across IND / blackhole / CAF updates

  /** Fresh unevaluated thunk that a leg may claim (blackhole) and publish. */
  private static Thunk freshThunk(String name) {
    return new Thunk(Info.thunk(new FailCode(), 0, name));
  }

  private static void keySurvival() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    // IND update: the key thunk passes through BLACKHOLE (test claim) and is
    // then published over the key box. Rooting the settled thunk keeps the
    // weak live — no dangling key after the update.
    Object key = box("ind-key");
    Thunk link = freshThunk("ind-link");
    if (!link.tryClaimForTest() || link.stateAcquire() != Thunk.BLACKHOLE) {
      throw new AssertionError("test claim did not blackhole");
    }
    link.publish(key);
    if (link.stateAcquire() != Thunk.INDIRECTION || link.payload() != key) {
      throw new AssertionError("publish did not settle over the key");
    }
    Weak.mk(mut, key, box("ind-v"), act());
    Weak ind = (Weak) mut.r[0];
    RootSnapshot linkRooted =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(link)).build();
    WeakTrace.PassResult linkPass = WeakTrace.runPass(parked, linkRooted);
    check("key.ind-update-survives",
        !linkPass.aborted && linkPass.deaths == 0
            && Weak.deRef(probe, ind) == Abi.RETURN && probe.w[0] == 1
            && probe.r[0] != null,
        "aborted=" + linkPass.aborted + " deaths=" + linkPass.deaths
            + " w0=" + probe.w[0]);

    // Explicit touch# keepAlive barriers around the settled link: the fenced
    // key stays strongly reachable through the rooted pass, which still
    // reports zero deaths with a live dereference.
    Thunk.touch(key);
    Thunk.touch(link);
    WeakTrace.PassResult fencedPass = WeakTrace.runPass(parked, linkRooted);
    Thunk.touch(key);
    Thunk.touch(link);
    check("touch.keepalive-stable",
        !fencedPass.aborted && fencedPass.deaths == 0
            && Weak.deRef(probe, ind) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + fencedPass.aborted + " deaths=" + fencedPass.deaths
            + " w0=" + probe.w[0]);

    // Same shape with no roots: the weak dies cleanly (sentinel, cleared).
    RootSnapshot none = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult gone = WeakTrace.runPass(parked, none);
    check("key.ind-update-unrooted-dies",
        !gone.aborted && gone.deaths == 1
            && Weak.deRef(probe, ind) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY && ind.key() == null,
        "aborted=" + gone.aborted + " deaths=" + gone.deaths);
    Weak.resetForTest();

    // Rooting the payload directly (post-update settled value) also keeps
    // the weak live through the canonical settled-chain rule.
    Object key2 = box("ind-key2");
    Thunk link2 = freshThunk("ind-link2");
    link2.publish(key2);
    Weak.mk(mut, key2, box("ind-v2"), act());
    Weak ind2 = (Weak) mut.r[0];
    RootSnapshot payloadRooted =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(key2)).build();
    WeakTrace.PassResult payloadPass = WeakTrace.runPass(parked, payloadRooted);
    check("key.ind-payload-root-survives",
        !payloadPass.aborted && payloadPass.deaths == 0
            && Weak.deRef(probe, ind2) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + payloadPass.aborted + " w0=" + probe.w[0]);
    Weak.resetForTest();

    // CAF path: the key rooted only through the snapshot cafs set (the CAF
    // root set) stays live; without it the weak dies.
    Object cafKey = box("caf-key");
    Weak.mk(mut, cafKey, box("caf-v"), act());
    Weak caf = (Weak) mut.r[0];
    RootSnapshot cafRooted =
        new RootSnapshot.Builder().addFiber(parked).cafs(List.of(cafKey)).build();
    WeakTrace.PassResult cafPass = WeakTrace.runPass(parked, cafRooted);
    check("key.caf-rooted-live",
        !cafPass.aborted && cafPass.deaths == 0
            && Weak.deRef(probe, caf) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + cafPass.aborted + " w0=" + probe.w[0]);
    Weak.resetForTest();

    // CAF update: a CAF cell (thunk) evaluated to an indirection over the
    // key, rooted through cafs, keeps the weak live after the update.
    Object cafKey2 = box("caf-key2");
    Thunk cafCell = freshThunk("caf-cell");
    cafCell.publish(cafKey2);
    Weak.mk(mut, cafKey2, box("caf-v2"), act());
    Weak caf2 = (Weak) mut.r[0];
    RootSnapshot cafCellRooted =
        new RootSnapshot.Builder().addFiber(parked).cafs(List.of(cafCell)).build();
    WeakTrace.PassResult cafCellPass = WeakTrace.runPass(parked, cafCellRooted);
    check("key.caf-ind-update-survives",
        !cafCellPass.aborted && cafCellPass.deaths == 0
            && Weak.deRef(probe, caf2) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + cafCellPass.aborted + " deaths=" + cafCellPass.deaths
            + " w0=" + probe.w[0]);

    RootSnapshot none2 = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult cafGone = WeakTrace.runPass(parked, none2);
    check("key.caf-unrooted-dies",
        !cafGone.aborted && cafGone.deaths == 1
            && Weak.deRef(probe, caf2) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY,
        "aborted=" + cafGone.aborted + " deaths=" + cafGone.deaths);
    Weak.resetForTest();
  }

  // ------------------- StableName# structural hashing consistency

  private static void stableNameHashing() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    Object target = box("sn-target");
    Object n1 = StableTable.makeStableName(target);
    Object n2 = StableTable.makeStableName(target);
    check("sn.same-referent-same-id",
        n1 == n2 && StableTable.stableNameToInt(n1) == StableTable.stableNameToInt(n2),
        "entries split for one referent");
    Object other = box("sn-other");
    Object n3 = StableTable.makeStableName(other);
    check("sn.distinct-referents-distinct-ids",
        n1 != n3 && !n1.equals(n3)
            && StableTable.stableNameToInt(n1) != StableTable.stableNameToInt(n3),
        "entries collide for distinct referents");
    check("sn.hash-is-identity",
        n1.hashCode() == System.identityHashCode(target)
            && n2.hashCode() == n1.hashCode(),
        "hashCode=" + n1.hashCode());

    // Structural consistency across indirection: naming a settled thunk
    // resolves to its payload's entry (same id, same object).
    Thunk ind = freshThunk("sn-ind");
    ind.publish(target);
    Object nInd = StableTable.makeStableName(ind);
    check("sn.ind-resolves-to-payload", nInd == n1,
        "indirection named a different entry");

    // Ids survive GC passes: killing weaks never disturbs live entries.
    long idBefore = StableTable.stableNameToInt(n1);
    long idOtherBefore = StableTable.stableNameToInt(n3);
    Weak.mk(mut, box("sn-cycle-k"), box("sn-cycle-v"), act());
    RootSnapshot empty = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult cycled = WeakTrace.runPass(parked, empty);
    check("sn.stable-across-passes",
        !cycled.aborted && cycled.deaths == 1
            && StableTable.makeStableName(target) == n1
            && StableTable.stableNameToInt(n1) == idBefore
            && StableTable.makeStableName(other) == n3
            && StableTable.stableNameToInt(n3) == idOtherBefore,
        "aborted=" + cycled.aborted + " id drifted");

    // A live stable entry for a key survives the death of a weak on it
    // (naming is pinned; liveness is explicit — INV-HEAP-002 boundary).
    Weak.resetForTest();
    Object shared = box("sn-shared");
    Object named = StableTable.makeStableName(shared);
    long namedId = StableTable.stableNameToInt(named);
    Weak.mk(mut, shared, box("sn-shared-v"), act());
    Weak onShared = (Weak) mut.r[0];
    WeakTrace.PassResult kill = WeakTrace.runPass(parked, empty);
    check("sn.survives-weak-death",
        !kill.aborted && kill.deaths == 1
            && StableTable.makeStableName(shared) == named
            && StableTable.stableNameToInt(named) == namedId
            && Weak.deRef(probe, onShared) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY,
        "aborted=" + kill.aborted + " deaths=" + kill.deaths);
    Weak.resetForTest();
  }

  // ------------------- deRefWeak# vs finalizer-drain race linearization

  private static void drainRaces() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    // Concurrent readers observe only whole states: live flag with the
    // value, or dead flag with the sentinel — never a mix, never a bare
    // null, never a throw — across an explicit finalization.
    Object raceValue = box("race-v");
    Weak.mk(mut, box("race-k"), raceValue, act());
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
    check("race.deref-finalize-linear",
        finSt == Abi.RETURN && incoherent.get() == null,
        "fault=" + incoherent.get());

    // Drain linearization: explicit finalizers race pass drains over 16
    // weaks; every action is delivered exactly once in total (explicit
    // winner lane plus pass death records), then the registry is empty.
    Weak.resetForTest();
    int total = 16;
    List<Weak> all = new ArrayList<>(total);
    for (int i = 0; i < total; i++) {
      int st = Weak.mk(mut, box("drain-k" + i), box("drain-v" + i), act());
      if (st != Abi.RETURN) {
        throw new AssertionError("drain build status=" + st);
      }
      all.add((Weak) mut.r[0]);
    }
    Set<Object> delivered =
        Collections.synchronizedSet(Collections.newSetFromMap(new IdentityHashMap<>()));
    AtomicInteger dupes = new AtomicInteger(0);
    AtomicReference<String> drainFault = new AtomicReference<>(null);
    AtomicBoolean stop = new AtomicBoolean(false);
    CountDownLatch go = new CountDownLatch(1);
    Thread drainer = new Thread(() -> {
      try {
        go.await();
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        return;
      }
      while (!stop.get()) {
        try {
          MVar g = new MVar();
          Fiber p = parkOn(g);
          RootSnapshot snap = new RootSnapshot.Builder().addFiber(p).build();
          WeakTrace.PassResult pass = WeakTrace.runPass(p, snap);
          if (!pass.aborted) {
            for (WeakTrace.Death d : pass.deathRecords) {
              if (d.action != null && !delivered.add(d.action)) {
                dupes.incrementAndGet();
              }
            }
          }
        } catch (Throwable th) {
          drainFault.compareAndSet(null, th.toString());
          return;
        }
      }
    });
    drainer.start();
    go.countDown();
    Fiber fin = fresh();
    for (Weak w : all) {
      int st = Weak.finalizeExplicit(fin, w);
      if (st == Abi.RETURN && fin.w[0] == 1) {
        if (!delivered.add(fin.r[0])) {
          dupes.incrementAndGet();
        }
      }
    }
    stop.set(true);
    drainer.join(30000);
    for (int i = 0; i < 10 && Weak.registrySize() > 0; i++) {
      WeakTrace.PassResult pass =
          WeakTrace.runPass(parked, new RootSnapshot.Builder().addFiber(parked).build());
      if (!pass.aborted) {
        for (WeakTrace.Death d : pass.deathRecords) {
          if (d.action != null && !delivered.add(d.action)) {
            dupes.incrementAndGet();
          }
        }
      }
    }
    check("race.drain-exactly-once",
        dupes.get() == 0 && delivered.size() == total && drainFault.get() == null,
        "dupes=" + dupes.get() + " delivered=" + delivered.size()
            + " fault=" + drainFault.get());
    check("race.drain-registry-empty", Weak.registrySize() == 0,
        "registry=" + Weak.registrySize());
    Weak.resetForTest();
  }

  // ------------------- G1 / Parallel GC stress

  /** Allocation storm plus explicit GC between passes (host-GC pressure). */
  private static void storm() {
    long sink = 0;
    for (int i = 0; i < 2000; i++) {
      byte[] garbage = new byte[4096];
      sink += garbage[0] + garbage.length;
    }
    if (sink == Long.MIN_VALUE) {
      System.out.println("unreachable storm sink");
    }
    System.gc();
  }

  private static void gcStorm() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    // A rooted weak survives storms: verdicts never flip under host-GC
    // pressure (the semantic pass consults no host reference state).
    Object key = box("storm-live-k");
    Object value = box("storm-live-v");
    Weak.mk(mut, key, value, act());
    Weak live = (Weak) mut.r[0];
    RootSnapshot rooted =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(key)).build();
    boolean stayed = true;
    for (int i = 0; i < 3; i++) {
      storm();
      WeakTrace.PassResult pass = WeakTrace.runPass(parked, rooted);
      stayed &= !pass.aborted && pass.deaths == 0
          && Weak.deRef(probe, live) == Abi.RETURN && probe.w[0] == 1
          && probe.r[0] == value;
    }
    check("gc.storm-rooted-live", stayed, "a rooted weak died under GC pressure");

    // An unrooted weak still dies exactly once across storms (storms pin
    // nothing; the registry stays NON-semantic under real collection).
    Weak.mk(mut, box("storm-dead-k"), box("storm-dead-v"), act());
    Weak dead = (Weak) mut.r[0];
    storm();
    WeakTrace.PassResult kill = WeakTrace.runPass(parked, rooted);
    storm();
    check("gc.storm-unrooted-dies",
        !kill.aborted && kill.deaths == 1
            && Weak.deRef(probe, dead) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY && probe.r[0] != null
            && dead.key() == null
            && Weak.deRef(probe, live) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + kill.aborted + " deaths=" + kill.deaths);

    // Flip consistency: the survivor above dies in the very next unrooted
    // pass after its root is dropped, even with a storm in between.
    storm();
    RootSnapshot empty = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult flip = WeakTrace.runPass(parked, empty);
    check("gc.storm-flip-consistent",
        !flip.aborted && flip.deaths == 1
            && Weak.deRef(probe, live) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY,
        "aborted=" + flip.aborted + " deaths=" + flip.deaths);
    check("gc.storm-registry-empty", Weak.registrySize() == 0,
        "registry=" + Weak.registrySize());
    Weak.resetForTest();
  }

  // ------------------- Fail-closed negative legs

  private static void failClosedNegatives() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    // Double finalizeWeak# is a dead-reporting no-op: the action is never
    // re-delivered, no lane is cleared to null, nothing throws.
    Weak.mk(mut, box("neg-k"), box("neg-v"), act());
    Weak fin = (Weak) mut.r[0];
    Object firstAction = null;
    int first = Weak.finalizeExplicit(mut, fin);
    if (first == Abi.RETURN && mut.w[0] == 1) {
      firstAction = mut.r[0];
    }
    boolean doubleOk = false;
    try {
      int second = Weak.finalizeExplicit(mut, fin);
      doubleOk = second == Abi.RETURN && mut.w[0] == 0
          && mut.r[0] == Weak.DUMMY && mut.r[0] != null && mut.r[0] != firstAction;
    } catch (Throwable th) {
      doubleOk = false;
    }
    check("neg.double-finalize-noop",
        first == Abi.RETURN && firstAction != null && doubleOk,
        "status=" + first);

    // deRefWeak# after explicit finalization reports absent (0 / Nothing):
    // w0=0 plus the canonical sentinel, never the value, never null.
    boolean absentClean = false;
    try {
      int st = Weak.deRef(probe, fin);
      absentClean = st == Abi.RETURN && probe.w[0] == 0
          && probe.r[0] == Weak.DUMMY && probe.r[0] != null;
    } catch (Throwable th) {
      absentClean = false;
    }
    check("neg.deref-after-finalize-absent", absentClean, "w0=" + probe.w[0]);

    // Null-key / null-value / null-finalizer registration refuses.
    check("neg.null-key-refuses",
        Weak.mk(mut, null, box("v"), act()) == Abi.FAULT, "accepted a null key");
    check("neg.null-value-refuses",
        Weak.mk(mut, box("k"), null, act()) == Abi.FAULT, "accepted a null value");
    check("neg.null-finalizer-refuses",
        Weak.mk(mut, box("k"), box("v"), null) == Abi.FAULT,
        "accepted a null finalizer");
    check("neg.null-nofinalizer-refuses",
        Weak.mkNoFinalizer(mut, null, box("v")) == Abi.FAULT,
        "accepted a null no-finalizer key");
    check("neg.corrupt-key-refuses",
        Weak.mk(mut, "not-a-heap-object", box("v"), act()) == Abi.FAULT,
        "accepted a JDK string key");

    // Corrupted / non-weak pointers passed to weak primitives refuse.
    check("neg.non-weak-deref-refuses",
        Weak.deRef(mut, box("not-a-weak")) == Abi.FAULT, "dereferenced a non-Weak");
    check("neg.non-weak-finalize-refuses",
        Weak.finalizeExplicit(mut, box("not-a-weak")) == Abi.FAULT,
        "finalized a non-Weak");
    check("neg.non-weak-addc-refuses",
        Weak.addC(mut, LibdwDisabled.poolReleaseAddress(), Addr.nullAddr(), 0L,
            Addr.nullAddr(), box("not-a-weak"))
            == Abi.FAULT,
        "attached to a non-Weak");
    check("neg.bad-fp-addc-refuses",
        Weak.mk(mut, box("addc-k"), box("addc-v"), act()) == Abi.RETURN
            && Weak.addC(mut, box("not-an-addr"), Addr.nullAddr(), 0L,
                Addr.nullAddr(), mut.r[0])
                == Abi.FAULT,
        "attached through a non-Addr function pointer");
    Weak.resetForTest();
    Weak.mk(mut, box("flag-k"), box("flag-v"), act());
    Weak flagged = (Weak) mut.r[0];
    check("neg.nonzero-flag-addc-refuses",
        Weak.addC(mut, LibdwDisabled.poolReleaseAddress(), Addr.nullAddr(), 1L,
            Addr.nullAddr(), flagged)
            == Abi.FAULT,
        "attached a two-pointer C finalizer");
    check("neg.dead-addc-reports-zero",
        Weak.finalizeExplicit(mut, flagged) == Abi.RETURN
            && Weak.addC(mut, LibdwDisabled.poolReleaseAddress(), Addr.nullAddr(), 0L,
                Addr.nullAddr(), flagged)
                == Abi.RETURN
            && mut.w[0] == 0,
        "w0=" + mut.w[0]);

    // Post-GC stale dereference: a collected weak never yields its value
    // or a bare null — always w0=0 plus the canonical sentinel.
    Weak.resetForTest();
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
    check("neg.registry-untouched", Weak.registrySize() == 0,
        "size=" + Weak.registrySize());
    Weak.resetForTest();
  }
}
