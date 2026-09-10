// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Random;
import java.util.Set;
import java.util.TreeSet;

/**
 * Executable HRP-001..010 graphs plus HRP-A09. Each case calls
 * {@link SemanticPass#run}. Not a reference model: this is the tracer under
 * test.
 *
 * <p>Every case takes an R7 {@link Defect} set. The shipped suite runs them all
 * with {@code Set.of()}; {@code HrpMain --reintroduce-admin-roots} runs each
 * with the defect its assertion guards and requires the case to FAIL.
 */
public final class HrpCases {
  public record Outcome(
      String id, boolean pass, String observation, String detail, String oracleFrozen) {}

  private HrpCases() {}

  public static List<Outcome> runAll() {
    List<Outcome> out = new ArrayList<>();
    Set<Defect> none = Set.of();
    out.add(hrp001(none));
    out.add(hrp002(none));
    out.add(hrp003(none));
    out.add(hrp004(none));
    out.add(hrp005(none));
    out.add(hrp006(none));
    out.add(hrp007(none));
    out.add(hrp008(none));
    out.add(hrp009(none));
    out.add(hrp010(none));
    out.add(hrpA09(none));
    out.add(hrp012(none));
    return out;
  }

  /** HRP-001: true root -> key; weak(key,value) retains value. */
  public static Outcome hrp001(Set<Defect> d) {
    Heap h = new Heap();
    HeapObject key = h.object("key");
    HeapObject val = h.object("val");
    h.addSemanticRoot(key);
    WeakRecord w = h.weak("wv", key, val, null);
    PassResult r = SemanticPass.run(h, d);
    boolean keyLive = r.marked(key);
    boolean valLive = r.marked(val);
    boolean retrievable = w.semanticallyRetrievable();
    boolean pass = keyLive && valLive && retrievable;
    String obs = "(\"HRP-001\",1," + cap(keyLive) + "," + cap(valLive) + ")";
    return new Outcome(
        "HRP-001",
        pass,
        obs,
        "keyMarked=" + keyLive + " valueMarked=" + valLive + " retrievable=" + retrievable,
        "(\"HRP-001\",1,True,True)");
  }

  /** HRP-002: only weak record holds key/value; value -> key; both inactive. */
  public static Outcome hrp002(Set<Defect> d) {
    Heap h = new Heap();
    HeapObject key = h.object("keyRef");
    HeapObject val = h.object("valueNode");
    val.addEdge(EdgeKind.STRONG, key);
    WeakRecord w = h.weak("w", key, val, null);
    PassResult r = SemanticPass.run(h, d);
    boolean cycleActive = r.marked(key) || r.marked(val) || w.semanticallyRetrievable();
    boolean gone = !w.semanticallyRetrievable() && !r.marked(key) && !r.marked(val);
    boolean pass = gone && !cycleActive;
    String obs = "(\"HRP-002\"," + cap(gone) + ")";
    return new Outcome(
        "HRP-002",
        pass,
        obs,
        "keyMarked=" + r.marked(key) + " valueMarked=" + r.marked(val)
            + " retrievable=" + w.semanticallyRetrievable() + " rounds=" + r.rounds(),
        "(\"HRP-002\",True)");
  }

  /**
   * HRP-003: chained ephemerons; root keeps k1; v1 is k2. Weaks are inserted
   * last-to-first so a single weak-list scan misses v2 (the frozen falsifier
   * for a one-pass algorithm). The full fixed point must still activate both.
   */
  public static Outcome hrp003(Set<Defect> d) {
    Heap probe = chain(2, true);
    PassResult one = SemanticPass.runWeakScans(probe, 1, false, d);
    WeakRecord probeV1 = weak(probe, "w0");
    WeakRecord probeV2 = weak(probe, "w1");
    boolean oneMissesV2 = one.marked(probeV1.value()) && !one.marked(probeV2.value());

    Heap h = chain(2, true);
    PassResult r = SemanticPass.run(h, d);
    WeakRecord w0 = weak(h, "w0");
    WeakRecord w1 = weak(h, "w1");
    boolean v1 = r.marked(w0.value()) && w0.semanticallyRetrievable();
    boolean v2 = r.marked(w1.value()) && w1.semanticallyRetrievable();
    boolean pass = v1 && v2 && oneMissesV2 && r.rounds() >= 2;
    String obs = "(\"HRP-003\"," + cap(v1) + "," + cap(v2) + ")";
    return new Outcome(
        "HRP-003",
        pass,
        obs,
        "v1="
            + v1
            + " v2="
            + v2
            + " rounds="
            + r.rounds()
            + " onePassMissesV2="
            + oneMissesV2
            + " onePassV1="
            + one.marked(probeV1.value())
            + " onePassV2="
            + one.marked(probeV2.value()),
        "(\"HRP-003\",True,True)");
  }

  /** Legacy two-argument form kept for the frozen {@code countAdmin} control. */
  public static Outcome hrp004(boolean countAdmin) {
    return hrp004(countAdmin ? Set.of(Defect.ADMIN_ROOTS_SEMANTIC) : Set.of());
  }

  /**
   * HRP-004. Two graphs, both aimed at the frozen falsifier "Java strong admin
   * refs make it active".
   *
   * <p>(a) The inactive two-ephemeron cycle, now with a real administrative
   * object {@code adm}: the runtime holds it (it is an {@link
   * Heap#addAdminRoot admin root}) and it carries {@link EdgeKind#ADMIN_ONLY}
   * edges to both ephemeron keys. Nothing in the graph may be marked.
   *
   * <p>(b) A LIVE root whose continuation has an {@code ADMIN_ONLY} edge to an
   * otherwise dead resource. Root and continuation are marked; the resource is
   * not. Without (b) no assertion in the suite distinguishes an ADMIN_ONLY edge
   * from a STRONG one -- before 2026-09-05 {@code ADMIN_ONLY} was declared and
   * never constructed anywhere in this spike.
   */
  public static Outcome hrp004(Set<Defect> d) {
    Heap h = twoEphemeronCycle();
    PassResult r = SemanticPass.run(h, d);
    boolean anyMarked = false;
    for (HeapObject o : h.registry()) {
      anyMarked |= r.marked(o);
    }
    boolean anyRetrievable = false;
    for (WeakRecord w : h.weaks()) {
      anyRetrievable |= w.semanticallyRetrievable();
    }
    boolean allInactive = !anyMarked && !anyRetrievable;

    Heap h2 = new Heap();
    HeapObject fiber = h2.object("fiber");
    HeapObject cont = h2.object("continuation");
    HeapObject res = h2.object("resource");
    fiber.addEdge(EdgeKind.STRONG, cont);
    cont.addEdge(EdgeKind.ADMIN_ONLY, res);
    h2.addSemanticRoot(fiber);
    PassResult r2 = SemanticPass.run(h2, d);
    boolean adminEdgeNotFollowed = r2.marked(fiber) && r2.marked(cont) && !r2.marked(res);

    boolean pass = allInactive && adminEdgeNotFollowed;
    return new Outcome(
        "HRP-004",
        pass,
        "allInactive=" + allInactive + " adminEdgeNotFollowed=" + adminEdgeNotFollowed,
        "defects=" + names(d) + " anyMarked=" + anyMarked
            + " anyRetrievable=" + anyRetrievable + " rounds=" + r.rounds()
            + " adminEdges=2 resourceMarked=" + r2.marked(res),
        null);
  }

  /** HRP-005: key dies after a live pass; clear exactly once. */
  public static Outcome hrp005(Set<Defect> d) {
    Heap h = new Heap();
    HeapObject key = h.object("key");
    HeapObject val = h.object("val");
    HeapObject fin = h.object("fin");
    h.addSemanticRoot(key);
    WeakRecord w = h.weak("w", key, val, fin);
    PassResult live = SemanticPass.run(h, d);
    int clearsAfterLive = w.clearCount();
    int finAfterLive = w.finalizerScheduleCount();
    h.removeSemanticRoot(key);
    PassResult dead = SemanticPass.run(h, d);
    PassResult dead2 = SemanticPass.run(h, d);
    boolean once =
        live.marked(val)
            && clearsAfterLive == 0
            && finAfterLive == 0
            && w.clearCount() == 1
            && w.finalizerScheduleCount() == 1
            && dead2.rounds() >= 1
            && w.clearCount() == 1
            && w.finalizerScheduleCount() == 1
            && !dead.marked(val)
            && !w.semanticallyRetrievable();
    return new Outcome(
        "HRP-005",
        once,
        "clearCount=" + w.clearCount() + " finalizerScheduleCount=" + w.finalizerScheduleCount(),
        "liveVal=" + live.marked(val) + " deadVal=" + dead.marked(val),
        null);
  }

  /** Legacy one-argument form kept for the frozen {@code reactivateCleared} control. */
  public static Outcome hrp006(boolean reactivateCleared) {
    return hrp006(
        reactivateCleared ? Set.of(Defect.REACTIVATE_CLEARED_IF_KEY_MARKED) : Set.of());
  }

  /**
   * HRP-006 against S-1. Phase 1: dead key clears the record and schedules
   * the finalizer once. Phase 2: the finalizer as a semantic root keeps
   * key/value alive by ordinary reachability; the record STAYS CLEARED
   * ({@code semanticallyRetrievable()} remains false). Marking is not
   * {@code deRefWeak}.
   */
  public static Outcome hrp006(Set<Defect> d) {
    Heap h = new Heap();
    HeapObject key = h.object("key");
    HeapObject val = h.object("val");
    HeapObject fin = h.object("fin");
    fin.addEdge(EdgeKind.STRONG, key);
    fin.addEdge(EdgeKind.STRONG, val);
    WeakRecord w = h.weak("w", key, val, fin);
    PassResult phase1 = SemanticPass.run(h, d);
    boolean phase1Dead =
        !phase1.marked(key)
            && !phase1.marked(val)
            && !phase1.marked(fin)
            && w.finalizerScheduleCount() == 1
            && !w.semanticallyRetrievable();
    h.addSemanticRoot(fin);
    PassResult phase2 = SemanticPass.run(h, d);
    boolean ordinaryLive = phase2.marked(key) && phase2.marked(val) && phase2.marked(fin);
    boolean stillCleared =
        !w.semanticallyRetrievable()
            && w.state() == WeakRecord.State.CLEARED
            && w.clearCount() == 1
            && w.finalizerScheduleCount() == 1;
    // S-1 corollary, and the assertion that makes the weak loop's "active"
    // quantifier load-bearing: a CLEARED record no longer participates in
    // activation, even when its key becomes semantically live again. The
    // finalizer here closes over the KEY ONLY, so the value has no other way to
    // be marked and the two readings are distinguishable.
    Heap h3 = new Heap();
    HeapObject k3 = h3.object("key3");
    HeapObject v3 = h3.object("val3");
    HeapObject f3 = h3.object("fin3");
    f3.addEdge(EdgeKind.STRONG, k3);
    WeakRecord w3 = h3.weak("w3", k3, v3, f3);
    SemanticPass.run(h3, d);
    h3.addSemanticRoot(f3);
    PassResult phase3 = SemanticPass.run(h3, d);
    boolean clearedStaysOut =
        phase3.marked(k3)
            && !phase3.marked(v3)
            && !w3.semanticallyRetrievable()
            && w3.clearCount() == 1;

    boolean pass = phase1Dead && ordinaryLive && stillCleared && clearedStaysOut;
    return new Outcome(
        "HRP-006",
        pass,
        "phase1Dead="
            + phase1Dead
            + " ordinaryLive="
            + ordinaryLive
            + " stillCleared="
            + stillCleared
            + " clearedStaysOut="
            + clearedStaysOut
            + " retrievable="
            + w.semanticallyRetrievable(),
        "finSched="
            + w.finalizerScheduleCount()
            + " clearCount="
            + w.clearCount()
            + " defects="
            + names(d)
            + " S-1=clearing-is-terminal",
        null);
  }

  /**
   * HRP-007: host GC before the pass does not drop admin-retained records.
   *
   * <p>REPORTED VACUITY, not removed. {@code registry().size()} on a strongly
   * held {@code ArrayList} cannot change, so on the shipped path this assertion
   * is true by construction and {@code System.gc()} contributes nothing. The
   * {@link Defect#DROP_ADMIN_RETENTION} control below shows the assertion is at
   * least sensitive to admin retention being absent -- it does NOT show the host
   * collector could ever have taken these objects. Under the FREEZE-CRITERIA
   * prohibition on {@code java.lang.ref.WeakReference} the tracer cannot
   * exhibit a real host-GC loss at all. Whether to replace the row is a
   * governor decision.
   */
  public static Outcome hrp007(Set<Defect> d) {
    Heap h = twoEphemeronCycle();
    WeakRecord w1 = h.weaks().get(0);
    int before = h.registry().size();
    int adminBefore = h.adminRetained().size();
    if (d.contains(Defect.DROP_ADMIN_RETENTION)) {
      h.dropAdminRetentionForR7();
    }
    for (int i = 0; i < 4; i++) {
      System.gc();
    }
    boolean recordsAvailable = h.registry().size() == before && h.adminRetained().size() == adminBefore;
    for (HeapObject o : h.adminRetained()) {
      recordsAvailable &= o != null && o.id() != null;
    }
    PassResult r = SemanticPass.run(h, d);
    boolean stillInactive = !r.marked(w1.key());
    boolean pass = recordsAvailable && stillInactive;
    return new Outcome(
        "HRP-007",
        pass,
        "recordsAvailable=" + recordsAvailable + " stillInactive=" + stillInactive,
        "registry=" + h.registry().size() + "/" + before
            + " adminRetained=" + h.adminRetained().size() + "/" + adminBefore
            + " mechanism=admin registry holds ordinary Java fields; host GC cannot drop them"
            + " VACUITY=assertion true by construction on the shipped path; see javadoc",
        null);
  }

  /**
   * HRP-008: repeated host GC during mutator phases. Structural: admin
   * strong fields make classified objects impossible to lose while
   * registered. Also N=32 GC+pass pairs (seed 20260820) must agree.
   *
   * <p>REPORTED VACUITY, not removed. {@code System.gc()} cannot perturb a
   * strongly held graph, so {@code stable=true} is a determinism check on a
   * pure function, not a host-timing measurement. N=32 bounds nothing about the
   * host collector; it bounds nothing at all here, because the draws are not
   * draws. The {@link Defect#DROP_ADMIN_RETENTION} control drops retention at
   * iteration 16 and shows the loop would notice an outcome that changed
   * mid-run; that is a property of the DETECTOR, not evidence about host GC.
   */
  /**
   * HRP-012 (M-E, Goal 0021 review round 2): {@code activateWeaksAgainst} must
   * agree with the activation inside {@link SemanticPass#run}.
   *
   * <p>The two encode the same rule twice. {@code run}'s copy is the one a
   * future revision edits -- the A-09 key-conditioned reading is recorded in the
   * spec as yielding to a normative reclassification -- and nothing bound the
   * copy {@code DeadlockPass} depends on. Drift would be silent: only the three
   * DEAD shapes would notice, and only if they happened to cover it.
   *
   * <p>The property: over randomly generated weak graphs, marking without
   * clearing and then iterating {@code activateWeaksAgainst} to a fixed point
   * must reach exactly the mark set {@code run} reaches.
   */
  public static Outcome hrp012(Set<Defect> d) {
    Random rnd = new Random(20260821L);
    int n = 64;
    int agree = 0;
    String firstDisagreement = null;

    // Targeted shape, constructed the way DeadlockPass actually uses this.
    //
    // Two earlier attempts did NOT discriminate, and both failures are worth
    // recording. Random graphs alone never produced the state the two guards
    // disagree on. Then a hand-built shape still agreed, because `markOnly`
    // shares `run`'s activation loop and had ALREADY activated the weak --
    // leaving `activateWeaksAgainst` a no-op, so the test compared `run` with
    // itself.
    //
    // The rule is only exercised when a key becomes marked AFTER the mark
    // phase, which is exactly what a wait edge does. Simulate that: arm A makes
    // the key a root so `run` sees it; arm B does not, then adds the key to the
    // mark set by hand and iterates. The value is a root in both, so the
    // FINALIZER clause is the only thing that can differ.
    {
      Heap a = new Heap();
      Heap b = new Heap();
      HeapObject ka = a.object("k");
      HeapObject va = a.object("v");
      HeapObject fa = a.object("f");
      HeapObject kb = b.object("k");
      HeapObject vb = b.object("v");
      HeapObject fb = b.object("f");
      a.addSemanticRoot(ka);
      a.addSemanticRoot(va);
      b.addSemanticRoot(vb);          // key deliberately NOT a root here
      a.weak("wf", ka, va, fa);
      b.weak("wf", kb, vb, fb);

      Set<String> viaRun0 = new TreeSet<>();
      for (HeapObject o : SemanticPass.run(a, d).markedSet()) {
        viaRun0.add(o.id());
      }
      Set<HeapObject> m0 = new HashSet<>(SemanticPass.markOnly(b).markedSet());
      m0.add(kb);                     // the late discovery a wait edge performs
      int g0 = 0;
      while (SemanticPass.activateWeaksAgainst(b, m0)) {
        if (++g0 > SemanticPass.MAX_ROUNDS) {
          break;
        }
      }
      Set<String> viaSplit0 = new TreeSet<>();
      for (HeapObject o : m0) {
        viaSplit0.add(o.id());
      }
      n++;
      if (viaRun0.equals(viaSplit0)) {
        agree++;
      } else {
        firstDisagreement = "late-key-finalizer run=" + viaRun0 + " split=" + viaSplit0;
      }
    }

    for (int i = 0; i < n - 1; i++) {
      Heap a = new Heap();
      Heap b = new Heap();
      int objs = 3 + rnd.nextInt(6);
      HeapObject[] oa = new HeapObject[objs];
      HeapObject[] ob = new HeapObject[objs];
      for (int k = 0; k < objs; k++) {
        oa[k] = a.object("o" + k);
        ob[k] = b.object("o" + k);
      }
      int roots = 1 + rnd.nextInt(2);
      for (int k = 0; k < roots; k++) {
        int r = rnd.nextInt(objs);
        a.addSemanticRoot(oa[r]);
        b.addSemanticRoot(ob[r]);
      }
      int weaks = 1 + rnd.nextInt(3);
      for (int k = 0; k < weaks; k++) {
        int ki = rnd.nextInt(objs);
        int vi = rnd.nextInt(objs);
        int fi = rnd.nextInt(objs + 1);
        HeapObject fa = fi == objs ? null : oa[fi];
        HeapObject fb = fi == objs ? null : ob[fi];
        a.weak("w" + k, oa[ki], oa[vi], fa);
        b.weak("w" + k, ob[ki], ob[vi], fb);
      }

      Set<String> viaRun = new TreeSet<>();
      for (HeapObject o : SemanticPass.run(a, d).markedSet()) {
        viaRun.add(o.id());
      }

      Set<HeapObject> marked = new HashSet<>(SemanticPass.markOnly(b).markedSet());
      int guard = 0;
      while (SemanticPass.activateWeaksAgainst(b, marked)) {
        if (++guard > SemanticPass.MAX_ROUNDS) {
          break;
        }
      }
      Set<String> viaSplit = new TreeSet<>();
      for (HeapObject o : marked) {
        viaSplit.add(o.id());
      }

      if (viaRun.equals(viaSplit)) {
        agree++;
      } else if (firstDisagreement == null) {
        firstDisagreement = "graph#" + i + " run=" + viaRun + " split=" + viaSplit;
      }
    }
    boolean pass = agree == n;
    return new Outcome(
        "HRP-012",
        pass,
        "N=" + n + " agree=" + agree + " disagree=" + (n - agree)
            + (firstDisagreement == null ? "" : " first=" + firstDisagreement),
        "mechanism=markOnly + activateWeaksAgainst iterated to a fixed point must equal"
            + " SemanticPass.run's mark set; binds the duplicated activation rule so a"
            + " revision to one copy cannot silently diverge from the copy DeadlockPass"
            + " uses",
        "BOUND=random weak graphs, seed 20260821, no wait edges (DeadlockPass owns those)");
  }

  public static Outcome hrp008(Set<Defect> d) {
    final int n = 32;
    Heap h = new Heap();
    HeapObject key = h.object("key");
    HeapObject val = h.object("val");
    h.addSemanticRoot(key);
    h.weak("w", key, val, null);
    PassResult first = SemanticPass.run(h, d);
    boolean val0 = first.marked(val);
    boolean stable = true;
    Random rnd = new Random(20260820L);
    for (int i = 0; i < n; i++) {
      if (rnd.nextBoolean()) {
        System.gc();
      }
      if (i == 16 && d.contains(Defect.DROP_ADMIN_RETENTION)) {
        h.dropAdminRetentionForR7();
      }
      PassResult r = SemanticPass.run(h, d);
      if (r.marked(val) != val0 || r.marked(key) != first.marked(key)) {
        stable = false;
        break;
      }
    }
    boolean pass = val0 && stable;
    return new Outcome(
        "HRP-008",
        pass,
        "N=" + n + " stable=" + stable + " rule-of-three-bound=N/A-VACUOUS",
        "mechanism=admin-retained ordinary Java fields; host GC cannot change the classified graph"
            + " VACUITY=System.gc() cannot perturb a strongly held graph; the N=32 loop is a"
            + " determinism check on a pure function and its 3/N bounds nothing about host GC",
        null);
  }

  /**
   * HRP-009: chain of length 64 (contract max) terminates and activates all.
   * Two further assertions exercise the tracer's own declared resource bounds,
   * which were {@code throw} statements no case could reach: a fixed point
   * declared to fit in three rounds but needing eight must throw, and a heap
   * over {@link SemanticPass#MAX_OBJECTS} must throw. The round-cap probe uses a
   * chain of 8, inside {@code hrp_max_chain_length = 64}; the object-cap probe
   * uses unlinked objects, so it is not a chain at all.
   */
  public static Outcome hrp009(Set<Defect> d) {
    int n = 64;
    Heap h = chain(n, true);
    PassResult r = SemanticPass.run(h, d);
    boolean all = true;
    for (WeakRecord w : h.weaks()) {
      all &= r.marked(w.value()) && w.semanticallyRetrievable();
    }
    boolean bounded = r.rounds() <= SemanticPass.MAX_ROUNDS && r.rounds() >= 1;

    boolean roundCapFailsClosed = false;
    String roundCapMsg = "";
    try {
      SemanticPass.runBounded(chain(8, true), 3, d);
    } catch (IllegalStateException ex) {
      roundCapFailsClosed = ex.getMessage().contains("max fixed-point rounds exceeded");
      roundCapMsg = ex.getMessage();
    }

    Heap big = new Heap();
    for (int i = 0; i <= SemanticPass.MAX_OBJECTS; i++) {
      big.object("o" + i);
    }
    boolean objectCapFailsClosed = false;
    String objectCapMsg = "";
    try {
      SemanticPass.run(big, d);
    } catch (IllegalStateException ex) {
      objectCapFailsClosed = ex.getMessage().contains("max objects exceeded");
      objectCapMsg = ex.getMessage();
    }

    boolean pass = all && bounded && roundCapFailsClosed && objectCapFailsClosed;
    return new Outcome(
        "HRP-009",
        pass,
        "chain=" + n + " allActivated=" + all + " rounds=" + r.rounds()
            + " roundCapFailsClosed=" + roundCapFailsClosed
            + " objectCapFailsClosed=" + objectCapFailsClosed,
        "maxRounds=" + SemanticPass.MAX_ROUNDS + " maxObjects=" + SemanticPass.MAX_OBJECTS
            + " roundCap=\"" + roundCapMsg + "\" objectCap=\"" + objectCapMsg + "\"",
        null);
  }

  /** HRP-010: unclassified field fails closed. */
  public static Outcome hrp010(Set<Defect> d) {
    Heap h = new Heap();
    HeapObject a = h.object("a");
    HeapObject b = h.object("b");
    a.addEdge(EdgeKind.UNCLASSIFIED, b);
    h.addSemanticRoot(a);
    boolean failedClosed = false;
    String msg = "";
    try {
      SemanticPass.run(h, d);
    } catch (UnclassifiedFieldException ex) {
      failedClosed = true;
      msg = ex.getMessage();
    }
    return new Outcome("HRP-010", failedClosed, "failedClosed=" + failedClosed, msg, null);
  }

  /**
   * HRP-A09: the A-09 confluence case. NOT a frozen matrix row -- it tests the
   * 2026-09-05 amendment to REACHABILITY-AND-GC.md section 5, which the frozen
   * matrix predates.
   *
   * <p>The amendment's own minimal non-degenerate witness, extended to
   * {@code deRefWeak}: {@code R -> K}; {@code wb = (K, V, no finalizer)} FIRST
   * in the weak list; {@code wa = (K, V, finalizer FA)}; {@code FA -> K2};
   * {@code wc = (K2, V2)}.
   *
   * <p>Section 5 fixes no enumeration order, so forward and reverse are both
   * conforming. Under the KEY-CONDITIONED guard both orders mark {@code FA} and
   * leave {@code wc} retrievable. Under the LITERAL guard, forward marks
   * {@code V} first, which makes the anti-monotone conjunct false before
   * {@code wa} is reached, so {@code FA} is never activated, {@code K2} is never
   * reached, and {@code wc} is CLEARED -- while reverse marks {@code FA} and
   * leaves {@code wc} live. That is {@code deRefWeak wc} returning {@code Just}
   * or {@code Nothing} depending on enumeration order.
   *
   * <p>This is the case the suite lacked: reverting commit dc46016 left
   * {@code out/hrp-outcomes.txt} BYTE-IDENTICAL, so the suite was blind to the
   * change its correctness now depends on.
   */
  public static Outcome hrpA09(Set<Defect> d) {
    Set<Defect> fwd = plus(d, null);
    Set<Defect> rev = plus(d, Defect.REVERSE_WEAK_ORDER);

    A09 f = a09(fwd);
    A09 v = a09(rev);

    boolean confluent =
        f.markedIds.equals(v.markedIds) && f.weakStates.equals(v.weakStates);
    boolean finalizerActivated = f.faMarked && v.faMarked;
    boolean wcSurvives = f.wcRetrievable && v.wcRetrievable && f.v2Marked && v.v2Marked;
    boolean pass = confluent && finalizerActivated && wcSurvives;
    return new Outcome(
        "HRP-A09",
        pass,
        "confluent=" + confluent
            + " finalizerActivated=" + finalizerActivated
            + " wcSurvives=" + wcSurvives,
        "forward{FA=" + f.faMarked + " V2=" + f.v2Marked + " wc=" + f.wcState + "}"
            + " reverse{FA=" + v.faMarked + " V2=" + v.v2Marked + " wc=" + v.wcState + "}"
            + " forwardMarked=" + f.markedIds + " reverseMarked=" + v.markedIds
            + " guard=" + (d.contains(Defect.LITERAL_VALUE_ONLY_GUARD)
                ? "literal-value-only" : "key-conditioned")
            + " note=not-a-frozen-matrix-row; tests the 2026-09-05 A-09 amendment",
        null);
  }

  private static final class A09 {
    TreeSet<String> markedIds;
    List<String> weakStates;
    boolean faMarked;
    boolean v2Marked;
    boolean wcRetrievable;
    String wcState;
  }

  private static A09 a09(Set<Defect> d) {
    Heap h = new Heap();
    HeapObject r = h.object("R");
    HeapObject k = h.object("K");
    HeapObject val = h.object("V");
    HeapObject fa = h.object("FA");
    HeapObject k2 = h.object("K2");
    HeapObject v2 = h.object("V2");
    r.addEdge(EdgeKind.STRONG, k);
    fa.addEdge(EdgeKind.STRONG, k2);
    h.addSemanticRoot(r);
    // wb first: forward enumeration marks V before wa is reached, which is what
    // makes the literal guard's anti-monotone conjunct false at wa.
    h.weak("wb", k, val, null);
    h.weak("wa", k, val, fa);
    WeakRecord wc = h.weak("wc", k2, v2, null);

    PassResult res = SemanticPass.run(h, d);
    A09 out = new A09();
    out.markedIds = new TreeSet<>();
    for (HeapObject o : res.markedSet()) {
      out.markedIds.add(o.id());
    }
    out.weakStates = new ArrayList<>();
    for (WeakRecord w : h.weaks()) {
      out.weakStates.add(w.id() + "=" + w.state());
    }
    out.faMarked = res.marked(fa);
    out.v2Marked = res.marked(v2);
    out.wcRetrievable = wc.semanticallyRetrievable();
    out.wcState = wc.state().toString();
    return out;
  }

  /**
   * HRP-004(a)'s graph, now carrying a real administrative object. {@code adm}
   * is registered as an administrative physical root and reaches both ephemeron
   * keys over {@link EdgeKind#ADMIN_ONLY} edges. On the shipped path it is
   * neither seeded nor followed, so nothing here is marked.
   */
  public static Heap twoEphemeronCycle() {
    Heap h = new Heap();
    HeapObject k1 = h.object("k1");
    HeapObject v1 = h.object("v1");
    HeapObject k2 = h.object("k2");
    HeapObject v2 = h.object("v2");
    HeapObject adm = h.object("adm");
    v1.addEdge(EdgeKind.STRONG, k2);
    v2.addEdge(EdgeKind.STRONG, k1);
    adm.addEdge(EdgeKind.ADMIN_ONLY, k1);
    adm.addEdge(EdgeKind.ADMIN_ONLY, k2);
    h.addAdminRoot(adm);
    h.weak("w1", k1, v1, null);
    h.weak("w2", k2, v2, null);
    return h;
  }

  public static Heap chain(int n, boolean rootFirst) {
    Heap h = new Heap();
    HeapObject[] keys = new HeapObject[n];
    HeapObject[] vals = new HeapObject[n];
    for (int i = 0; i < n; i++) {
      keys[i] = h.object("k" + i);
      vals[i] = h.object("v" + i);
    }
    for (int i = 0; i < n - 1; i++) {
      vals[i].addEdge(EdgeKind.STRONG, keys[i + 1]);
    }
    // Last-to-first so a one-pass scan of the list cannot activate the tail
    // (HRP-003 falsifier: "one-pass algorithm misses v2").
    for (int i = n - 1; i >= 0; i--) {
      h.weak("w" + i, keys[i], vals[i], null);
    }
    if (rootFirst) {
      h.addSemanticRoot(keys[0]);
    }
    return h;
  }

  private static WeakRecord weak(Heap h, String id) {
    for (WeakRecord w : h.weaks()) {
      if (id.equals(w.id())) {
        return w;
      }
    }
    throw new IllegalStateException("missing weak " + id);
  }

  private static Set<Defect> plus(Set<Defect> d, Defect extra) {
    Set<Defect> out = new java.util.HashSet<>(d);
    if (extra != null) {
      out.add(extra);
    }
    return out;
  }

  static String names(Set<Defect> d) {
    if (d.isEmpty()) {
      return "none";
    }
    TreeSet<String> s = new TreeSet<>();
    for (Defect x : d) {
      s.add(x.name());
    }
    return String.join("+", s);
  }

  private static String cap(boolean b) {
    return b ? "True" : "False";
  }
}
