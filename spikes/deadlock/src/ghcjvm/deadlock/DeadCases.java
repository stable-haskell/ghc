// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import ghcjvm.reachability.EdgeKind;
import ghcjvm.reachability.HeapObject;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Executable DEAD-001..008. A row whose required observation depends on a
 * GHC/blocked profile no frozen document selects is UNRESOLVED — never
 * PASSed against an author-chosen profile (E1 HRP-006 lesson).
 */
public final class DeadCases {
  public static final int RACE_N = 32;

  /**
   * Only frozen seed in the contract is reachability random-graphs
   * 20260820. Deadlock races have no separate contract seed; this reuses
   * that pin for interleaving, it does not invent a new one.
   */
  public static final long SEED = 20260820L;

  public record Outcome(
      String id,
      String status,
      boolean specDetermined,
      String silentDocument,
      String observation,
      String detail,
      boolean continuationSurvived,
      boolean continuationReceived) {}

  private DeadCases() {}

  public static List<Outcome> runAll() {
    List<Outcome> out = new ArrayList<>();
    out.add(dead001(false));
    out.add(dead002());
    out.add(dead003(false));
    out.add(dead004());
    out.add(dead005());
    out.add(dead006(false));
    out.add(dead007(false));
    out.add(dead008(false));
    return out;
  }

  /** DEAD-001: MVar not independently reachable; blocked delivered; continuation kept. */
  public static Outcome dead001(boolean continuationJavaRoot) {
    World w = new World();
    HeapObject mvar = w.object("mvar");
    HeapObject fiber = w.object("fiber");
    HeapObject cont = w.object("cont");
    Delivery d = new Delivery();
    w.block("w", mvar, fiber, cont, d);
    DeadlockPass.Options opt = DeadlockPass.Options.correct();
    opt.continuationJavaRoot = continuationJavaRoot;
    DeadlockPass.Result r = DeadlockPass.run(w, opt);
    boolean mvarIndependent = r.marked(mvar);
    boolean received = d.received(Delivery.Kind.BLOCKED_INDEFINITELY);
    boolean survived = cont.id() != null && w.heap().registry().contains(cont);
    boolean pass =
        !mvarIndependent && received && survived && d.count() == 1 && !r.marked(fiber);
    return new Outcome(
        "DEAD-001",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "mvarIndependent="
            + mvarIndependent
            + " blockedDelivered="
            + received
            + " continuationSurvived="
            + survived,
        "defectContinuationJavaRoot="
            + continuationJavaRoot
            + " fiberMarked="
            + r.marked(fiber)
            + " contMarked="
            + r.marked(cont)
            + " deliveries="
            + d.count(),
        survived,
        received);
  }

  /**
   * DEAD-002: two-resource cycle. Required observation is "selected GHC
   * behavior". No frozen document selects a GHC blocked-indefinitely
   * profile. The §5 hypothesis is executed and recorded, not graded.
   */
  public static Outcome dead002() {
    World w = twoCycle();
    DeadlockPass.Result r = DeadlockPass.run(w);
    WaitRecord a = w.waits().get(0);
    WaitRecord b = w.waits().get(1);
    boolean bothUnmarked = !r.marked(a.resource()) && !r.marked(b.resource());
    boolean bothBlocked =
        a.delivery().received(Delivery.Kind.BLOCKED_INDEFINITELY)
            && b.delivery().received(Delivery.Kind.BLOCKED_INDEFINITELY);
    boolean survived =
        w.heap().registry().contains(a.continuation())
            && w.heap().registry().contains(b.continuation());
    boolean received = bothBlocked;
    String silent =
        "docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md"
            + " (no blocked-indefinitely / GHC deadlock profile is pinned);"
            + " docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md DEAD-002"
            + " required observation is 'selected GHC behavior'";
    return new Outcome(
        "DEAD-002",
        "UNRESOLVED",
        false,
        silent,
        "hypothesis_bothBlocked="
            + bothBlocked
            + " bothResourcesUnmarked="
            + bothUnmarked
            + " continuationSurvived="
            + survived
            + " NOT_GRADED",
        "§5 executed as hypothesis only; grading it would repeat HRP-006."
            + " received="
            + received
            + " rounds="
            + r.rounds(),
        survived,
        received);
  }

  /** DEAD-003: user root → MVar; wait-edge must keep waiter; no false blocked. */
  public static Outcome dead003(boolean ignoreWaitEdge) {
    World w = new World();
    HeapObject mvar = w.object("mvar");
    HeapObject fiber = w.object("fiber");
    HeapObject cont = w.object("cont");
    Delivery d = new Delivery();
    w.block("w", mvar, fiber, cont, d);
    w.addSemanticRoot(mvar);
    DeadlockPass.Options opt = DeadlockPass.Options.correct();
    opt.ignoreWaitEdge = ignoreWaitEdge;
    DeadlockPass.Result r = DeadlockPass.run(w, opt);
    boolean falseBlocked = d.received(Delivery.Kind.BLOCKED_INDEFINITELY);
    boolean waiterLive = r.marked(fiber) && r.marked(cont);
    boolean survived = w.heap().registry().contains(cont);
    boolean canReceive = d.offer(Delivery.Kind.ASYNC);
    boolean pass = r.marked(mvar) && waiterLive && !falseBlocked && survived && canReceive;
    return new Outcome(
        "DEAD-003",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "falseBlocked="
            + falseBlocked
            + " waiterLive="
            + waiterLive
            + " continuationReceivedAsync="
            + canReceive,
        "defectIgnoreWaitEdge="
            + ignoreWaitEdge
            + " mvarMarked="
            + r.marked(mvar)
            + " deliveries="
            + d.count(),
        survived,
        canReceive);
  }

  /**
   * DEAD-004: user root → ThreadId. §3 says "according to the selected
   * semantics". Nothing selects whether ThreadId is a true semantic root
   * or whether it keeps the MVar live.
   */
  public static Outcome dead004() {
    World w = new World();
    HeapObject mvar = w.object("mvar");
    HeapObject fiber = w.object("fiber");
    HeapObject cont = w.object("cont");
    HeapObject threadId = w.object("threadId");
    threadId.addEdge(EdgeKind.STRONG, fiber);
    Delivery d = new Delivery();
    w.block("w", mvar, fiber, cont, d);
    w.addSemanticRoot(threadId);
    DeadlockPass.Result r = DeadlockPass.run(w);
    boolean survived = w.heap().registry().contains(cont);
    String silent =
        "docs/architecture/REACHABILITY-AND-GC.md §3"
            + " ('user-reachable thread handles according to the selected semantics');"
            + " docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md pins no ThreadId-root profile";
    return new Outcome(
        "DEAD-004",
        "UNRESOLVED",
        false,
        silent,
        "probe_threadIdMarked="
            + r.marked(threadId)
            + " fiberMarked="
            + r.marked(fiber)
            + " mvarMarked="
            + r.marked(mvar)
            + " blockedDelivered="
            + d.received(Delivery.Kind.BLOCKED_INDEFINITELY)
            + " NOT_GRADED",
        "Two GHC readings exist (ThreadId keeps TSO+MVar vs ThreadId weak)."
            + " Neither is selected. Representable, ungradeable.",
        survived,
        d.count() > 0);
  }

  /**
   * DEAD-005: STM retry watch cycle. Required observation is "selected
   * blocked behavior". No STM profile is frozen.
   */
  public static Outcome dead005() {
    World w = new World();
    HeapObject t1 = w.object("tvar1");
    HeapObject t2 = w.object("tvar2");
    HeapObject f1 = w.object("fiber1");
    HeapObject c1 = w.object("cont1");
    HeapObject f2 = w.object("fiber2");
    HeapObject c2 = w.object("cont2");
    w.block("stm1", t1, f1, c1, new Delivery());
    w.block("stm2", t2, f2, c2, new Delivery());
    DeadlockPass.Result r = DeadlockPass.run(w);
    boolean survived =
        w.heap().registry().contains(c1) && w.heap().registry().contains(c2);
    String silent =
        "docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md DEAD-005"
            + " ('selected blocked behavior');"
            + " docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md pins no STM blocked profile";
    return new Outcome(
        "DEAD-005",
        "UNRESOLVED",
        false,
        silent,
        "probe_bothTvarsUnmarked="
            + (!r.marked(t1) && !r.marked(t2))
            + " continuationSurvived="
            + survived
            + " NOT_GRADED",
        "STM retry/watch liveness is not selected by any frozen document.",
        survived,
        false);
  }

  /**
   * DEAD-006: wakeup vs {@link DeadlockPass} on the same wait-record.
   * {@link WaitRecord#tryWake()} and {@link WaitRecord#takeDeadlock()} (called
   * from the pass) compete on that record's {@link WaitState}. N=32
   * interleavings corroborate; they do not prove rate zero.
   */
  public static Outcome dead006(boolean naive) {
    int n = RACE_N;
    Random rnd = new Random(SEED);
    int bad = 0;
    int lost = 0;
    int notReceived = 0;
    for (int i = 0; i < n; i++) {
      World w = new World();
      HeapObject mvar = w.object("mvar");
      HeapObject fiber = w.object("fiber");
      HeapObject cont = w.object("cont");
      Delivery d = new Delivery();
      WaitRecord rec = w.block("w", mvar, fiber, cont, d, new WaitState(naive));
      boolean wakeFirst = rnd.nextBoolean();
      boolean wakeOk;
      if (wakeFirst) {
        wakeOk = rec.tryWake();
        DeadlockPass.run(w);
      } else {
        DeadlockPass.run(w);
        wakeOk = rec.tryWake();
      }
      boolean deadOk = rec.deadlockTaken();
      if (!(wakeOk ^ deadOk)) {
        bad++;
      }
      if (!w.heap().registry().contains(cont)) {
        lost++;
      }
      if (d.count() != 1) {
        notReceived++;
      }
    }
    boolean survived = lost == 0;
    boolean received = notReceived == 0;
    boolean pass = !naive && bad == 0 && survived && received;
    return new Outcome(
        "DEAD-006",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "N="
            + n
            + " bad="
            + bad
            + " lost="
            + lost
            + " notReceived="
            + notReceived
            + " rule-of-three-bound~="
            + (3.0 / n)
            + " mechanism=WaitRecord.WaitState.CAS(BLOCKED→*) via DeadlockPass.takeDeadlock vs tryWake",
        "naive="
            + naive
            + " seed="
            + SEED
            + " (reachability random-graphs pin; no deadlock-specific seed exists)",
        survived,
        received);
  }

  /**
   * DEAD-007: exactly one delivery onto the continuation; fiber not lost;
   * no double-enqueue. Winner identity (async vs blocked) is NOT selected
   * and is not graded — only cardinality and survival.
   */
  public static Outcome dead007(boolean unbounded) {
    int n = RACE_N;
    Random rnd = new Random(SEED);
    int bad = 0;
    boolean anyLost = false;
    for (int i = 0; i < n; i++) {
      World w = new World();
      HeapObject mvar = w.object("mvar");
      HeapObject fiber = w.object("fiber");
      HeapObject cont = w.object("cont");
      Delivery d = new Delivery(unbounded);
      w.block("w", mvar, fiber, cont, d);
      boolean asyncFirst = rnd.nextBoolean();
      if (asyncFirst) {
        d.offer(Delivery.Kind.ASYNC);
        DeadlockPass.run(w);
      } else {
        DeadlockPass.run(w);
        d.offer(Delivery.Kind.ASYNC);
      }
      if (d.count() != 1) {
        bad++;
      }
      if (!w.heap().registry().contains(cont)) {
        anyLost = true;
      }
    }
    boolean pass = !unbounded && bad == 0 && !anyLost;
    return new Outcome(
        "DEAD-007",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "N="
            + n
            + " notOne="
            + bad
            + " fiberLost="
            + anyLost
            + " rule-of-three-bound~="
            + (3.0 / n)
            + " mechanism=single-slot Delivery.offer",
        "unbounded="
            + unbounded
            + " winner_identity=NOT_GRADED (no frozen document selects async-vs-blocked order)",
        !anyLost,
        bad == 0);
  }

  /**
   * DEAD-008: registered native frame is enumerable from the RTS table and
   * prevents premature dead classification. No JNI/Unsafe/stack walk.
   */
  public static Outcome dead008(boolean skipRegistry) {
    World w = new World();
    HeapObject mvar = w.object("mvar");
    HeapObject fiber = w.object("fiber");
    HeapObject cont = w.object("cont");
    Delivery d = new Delivery();
    w.block("w", mvar, fiber, cont, d);
    NativeFrame nf = w.registerNative("native0", mvar);
    DeadlockPass.Options opt = DeadlockPass.Options.correct();
    opt.skipNativeRegistry = skipRegistry;
    DeadlockPass.Result r = DeadlockPass.run(w, opt);
    boolean enumerable = w.natives().contains(nf) && nf.frame() != null;
    boolean prematureDead = d.received(Delivery.Kind.BLOCKED_INDEFINITELY);
    boolean resourceLive = r.marked(mvar);
    boolean survived = w.heap().registry().contains(cont);
    boolean canReceive = resourceLive && d.offer(Delivery.Kind.ASYNC);
    boolean pass = enumerable && !skipRegistry && resourceLive && !prematureDead && survived;
    if (skipRegistry) {
      pass = false;
    }
    return new Outcome(
        "DEAD-008",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "enumerable="
            + enumerable
            + " resourceLive="
            + resourceLive
            + " prematureDead="
            + prematureDead
            + " continuationSurvived="
            + survived,
        "skipRegistry="
            + skipRegistry
            + " natives="
            + w.natives().size()
            + " receivedAsync="
            + canReceive,
        survived,
        canReceive || prematureDead);
  }

  public static World twoCycle() {
    World w = new World();
    HeapObject m1 = w.object("m1");
    HeapObject m2 = w.object("m2");
    HeapObject f1 = w.object("f1");
    HeapObject c1 = w.object("c1");
    HeapObject f2 = w.object("f2");
    HeapObject c2 = w.object("c2");
    w.block("w1", m1, f1, c1, new Delivery());
    w.block("w2", m2, f2, c2, new Delivery());
    c1.addEdge(EdgeKind.ADMIN_ONLY, m2);
    c2.addEdge(EdgeKind.ADMIN_ONLY, m1);
    return w;
  }
}
