// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Executable HRP-001..010 graphs. Each case calls {@link SemanticPass#run}.
 * Not a reference model: this is the tracer under test.
 */
public final class HrpCases {
  public record Outcome(
      String id, boolean pass, String observation, String detail, String oracleFrozen) {}

  private HrpCases() {}

  public static List<Outcome> runAll() {
    List<Outcome> out = new ArrayList<>();
    out.add(hrp001());
    out.add(hrp002());
    out.add(hrp003());
    out.add(hrp004(false));
    out.add(hrp005());
    out.add(hrp006(false));
    out.add(hrp007());
    out.add(hrp008());
    out.add(hrp009());
    out.add(hrp010());
    return out;
  }

  /** HRP-001: true root → key; weak(key,value) retains value. */
  public static Outcome hrp001() {
    Heap h = new Heap();
    HeapObject key = h.object("key");
    HeapObject val = h.object("val");
    h.addSemanticRoot(key);
    WeakRecord w = h.weak("wv", key, val, null);
    PassResult r = SemanticPass.run(h);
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

  /** HRP-002: only weak record holds key/value; value → key; both inactive. */
  public static Outcome hrp002() {
    Heap h = new Heap();
    HeapObject key = h.object("keyRef");
    HeapObject val = h.object("valueNode");
    val.addEdge(EdgeKind.STRONG, key);
    WeakRecord w = h.weak("w", key, val, null);
    PassResult r = SemanticPass.run(h);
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
  public static Outcome hrp003() {
    Heap probe = chain(2, true);
    PassResult one = SemanticPass.runWeakScans(probe, 1, false);
    WeakRecord probeV1 = weak(probe, "w0");
    WeakRecord probeV2 = weak(probe, "w1");
    boolean oneMissesV2 = one.marked(probeV1.value()) && !one.marked(probeV2.value());

    Heap h = chain(2, true);
    PassResult r = SemanticPass.run(h);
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

  /** HRP-004: inactive two-ephemeron cycle; admin refs must not activate it. */
  public static Outcome hrp004(boolean countAdmin) {
    Heap h = twoEphemeronCycle();
    PassResult r = SemanticPass.run(h, countAdmin);
    boolean anyMarked = false;
    for (HeapObject o : h.registry()) {
      anyMarked |= r.marked(o);
    }
    boolean anyRetrievable = false;
    for (WeakRecord w : h.weaks()) {
      anyRetrievable |= w.semanticallyRetrievable();
    }
    boolean allInactive = !anyMarked && !anyRetrievable;
    boolean pass = allInactive;
    return new Outcome(
        "HRP-004",
        pass,
        "allInactive=" + allInactive,
        "countAdmin=" + countAdmin + " anyMarked=" + anyMarked
            + " anyRetrievable=" + anyRetrievable + " rounds=" + r.rounds(),
        null);
  }

  /** HRP-005: key dies after a live pass; clear exactly once. */
  public static Outcome hrp005() {
    Heap h = new Heap();
    HeapObject key = h.object("key");
    HeapObject val = h.object("val");
    HeapObject fin = h.object("fin");
    h.addSemanticRoot(key);
    WeakRecord w = h.weak("w", key, val, fin);
    PassResult live = SemanticPass.run(h);
    int clearsAfterLive = w.clearCount();
    int finAfterLive = w.finalizerScheduleCount();
    h.removeSemanticRoot(key);
    PassResult dead = SemanticPass.run(h);
    PassResult dead2 = SemanticPass.run(h);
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

  /**
   * HRP-006 against S-1. Phase 1: dead key clears the record and schedules
   * the finalizer once. Phase 2: the finalizer as a semantic root keeps
   * key/value alive by ordinary reachability; the record STAYS CLEARED
   * ({@code semanticallyRetrievable()} remains false). Marking is not
   * {@code deRefWeak}.
   *
   * @param reactivateCleared S-1 R7 defect: re-activate the record when the
   *     key is marked in phase 2.
   */
  public static Outcome hrp006(boolean reactivateCleared) {
    Heap h = new Heap();
    HeapObject key = h.object("key");
    HeapObject val = h.object("val");
    HeapObject fin = h.object("fin");
    fin.addEdge(EdgeKind.STRONG, key);
    fin.addEdge(EdgeKind.STRONG, val);
    WeakRecord w = h.weak("w", key, val, fin);
    PassResult phase1 = SemanticPass.run(h);
    boolean phase1Dead =
        !phase1.marked(key)
            && !phase1.marked(val)
            && !phase1.marked(fin)
            && w.finalizerScheduleCount() == 1
            && !w.semanticallyRetrievable();
    h.addSemanticRoot(fin);
    PassResult phase2 = SemanticPass.run(h, false, reactivateCleared);
    boolean ordinaryLive = phase2.marked(key) && phase2.marked(val) && phase2.marked(fin);
    boolean stillCleared =
        !w.semanticallyRetrievable()
            && w.state() == WeakRecord.State.CLEARED
            && w.clearCount() == 1
            && w.finalizerScheduleCount() == 1;
    boolean pass = phase1Dead && ordinaryLive && stillCleared;
    return new Outcome(
        "HRP-006",
        pass,
        "phase1Dead="
            + phase1Dead
            + " ordinaryLive="
            + ordinaryLive
            + " stillCleared="
            + stillCleared
            + " retrievable="
            + w.semanticallyRetrievable(),
        "finSched="
            + w.finalizerScheduleCount()
            + " clearCount="
            + w.clearCount()
            + " reactivateCleared="
            + reactivateCleared
            + " S-1=clearing-is-terminal",
        null);
  }

  /** HRP-007: host GC before the pass does not drop admin-retained records. */
  public static Outcome hrp007() {
    Heap h = twoEphemeronCycle();
    int before = h.registry().size();
    for (int i = 0; i < 4; i++) {
      System.gc();
    }
    boolean recordsAvailable = h.registry().size() == before;
    for (HeapObject o : h.adminRetained()) {
      recordsAvailable &= o != null && o.id() != null;
    }
    PassResult r = SemanticPass.run(h);
    boolean stillInactive = !r.marked(h.weaks().get(0).key());
    boolean pass = recordsAvailable && stillInactive;
    return new Outcome(
        "HRP-007",
        pass,
        "recordsAvailable=" + recordsAvailable + " stillInactive=" + stillInactive,
        "mechanism=admin registry holds ordinary Java fields; host GC cannot drop them",
        null);
  }

  /**
   * HRP-008: repeated host GC during mutator phases. Structural: admin
   * strong fields make classified objects impossible to lose while
   * registered. Also N=32 GC+pass pairs (seed 20260820) must agree.
   */
  public static Outcome hrp008() {
    final int n = 32;
    Heap h = new Heap();
    HeapObject key = h.object("key");
    HeapObject val = h.object("val");
    h.addSemanticRoot(key);
    h.weak("w", key, val, null);
    PassResult first = SemanticPass.run(h);
    boolean val0 = first.marked(val);
    boolean stable = true;
    Random rnd = new Random(20260820L);
    for (int i = 0; i < n; i++) {
      if (rnd.nextBoolean()) {
        System.gc();
      }
      PassResult r = SemanticPass.run(h);
      if (r.marked(val) != val0 || r.marked(key) != first.marked(key)) {
        stable = false;
        break;
      }
    }
    boolean pass = val0 && stable;
    return new Outcome(
        "HRP-008",
        pass,
        "N=" + n + " stable=" + stable + " rule-of-three-bound~=" + (3.0 / n),
        "mechanism=admin-retained ordinary Java fields; host GC cannot change the classified graph",
        null);
  }

  /** HRP-009: chain of length 64 (contract max) terminates and activates all. */
  public static Outcome hrp009() {
    int n = 64;
    Heap h = chain(n, true);
    PassResult r = SemanticPass.run(h);
    boolean all = true;
    for (WeakRecord w : h.weaks()) {
      all &= r.marked(w.value()) && w.semanticallyRetrievable();
    }
    boolean bounded = r.rounds() <= SemanticPass.MAX_ROUNDS && r.rounds() >= 1;
    boolean pass = all && bounded;
    return new Outcome(
        "HRP-009",
        pass,
        "chain=" + n + " allActivated=" + all + " rounds=" + r.rounds(),
        "maxRounds=" + SemanticPass.MAX_ROUNDS,
        null);
  }

  /** HRP-010: unclassified field fails closed. */
  public static Outcome hrp010() {
    Heap h = new Heap();
    HeapObject a = h.object("a");
    HeapObject b = h.object("b");
    a.addEdge(EdgeKind.UNCLASSIFIED, b);
    h.addSemanticRoot(a);
    boolean failedClosed = false;
    String msg = "";
    try {
      SemanticPass.run(h);
    } catch (UnclassifiedFieldException ex) {
      failedClosed = true;
      msg = ex.getMessage();
    }
    return new Outcome(
        "HRP-010",
        failedClosed,
        "failedClosed=" + failedClosed,
        msg,
        null);
  }

  public static Heap twoEphemeronCycle() {
    Heap h = new Heap();
    HeapObject k1 = h.object("k1");
    HeapObject v1 = h.object("v1");
    HeapObject k2 = h.object("k2");
    HeapObject v2 = h.object("v2");
    v1.addEdge(EdgeKind.STRONG, k2);
    v2.addEdge(EdgeKind.STRONG, k1);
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

  private static String cap(boolean b) {
    return b ? "True" : "False";
  }
}
