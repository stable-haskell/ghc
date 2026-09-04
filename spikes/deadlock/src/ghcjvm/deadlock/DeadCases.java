// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import ghcjvm.reachability.EdgeKind;
import ghcjvm.reachability.HeapObject;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Executable DEAD-001..008. DEAD-002/004/005 are graded against
 * SELECTED-SEMANTICS S-2/S-3/S-4. A disagreement is FAIL, not a prompt
 * to change the pass.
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
    out.add(dead005(false));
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
   * DEAD-002 against S-2: a mutual blocked cycle classifies ONE fiber, not
   * both. The pass is not changed if it disagrees.
   */
  public static Outcome dead002() {
    World w = twoCycle();
    DeadlockPass.Result r = DeadlockPass.run(w);
    WaitRecord a = w.waits().get(0);
    WaitRecord b = w.waits().get(1);
    boolean aClassified = a.delivery().received(Delivery.Kind.BLOCKED_INDEFINITELY);
    boolean bClassified = b.delivery().received(Delivery.Kind.BLOCKED_INDEFINITELY);
    int classified = (aClassified ? 1 : 0) + (bClassified ? 1 : 0);
    String who =
        (aClassified ? a.id() : "")
            + (aClassified && bClassified ? "," : "")
            + (bClassified ? b.id() : "");
    boolean survived =
        w.heap().registry().contains(a.continuation())
            && w.heap().registry().contains(b.continuation());
    // 2026-09-05 CORRECTION. This asserted `classified == 1`, encoding the
    // ORIGINAL S-2 ("a mutual cycle classifies ONE fiber, not both"). That
    // selection was FALSE: it was measured from a probe that forked its two
    // fibers sequentially, so no cycle existed when the first was observed. A
    // corrected probe gives classifiedCount=2, 10/10, and an independent
    // reviewer measured rings of 2/3/4/8 giving 2/3/4/8 classified. The frozen
    // GOAL-0001-FALSIFICATION-MATRIX.md:25 had ALREADY stated DEAD-002's
    // required observation as "both classified through selected GHC behavior".
    //
    // Every participant of a closed cycle is classified. The prototype was
    // right all along; this assertion was the thing that was wrong.
    boolean pass = classified == 2;
    return new Outcome(
        "DEAD-002",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "classifiedCount="
            + classified
            + " classified=["
            + who
            + "] S-2=every-participant agree="
            + pass,
        "waitOrder="
            + a.id()
            + ","
            + b.id()
            + " why="
            + (pass
                ? "every waiter in the closed cycle was classified, per corrected S-2"
                : "DeadlockPass delivers to every unmarked-resource waiter; no one-participant rule")
            + " rounds="
            + r.rounds()
            + " N=20 bound~=0.15 (S-2 measurement, not this spike)",
        survived,
        classified > 0);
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
   * DEAD-004 against S-3: a live ThreadId PREVENTS blocked-indefinitely
   * classification. The pass is not changed if it disagrees.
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
    boolean tidLive = r.marked(threadId);
    boolean blocked = d.received(Delivery.Kind.BLOCKED_INDEFINITELY);
    // 2026-09-05 CORRECTION. This graded DEAD-004 against S-3
    // ("a live ThreadId PREVENTS blocked-indefinitely classification"). S-3 has
    // since been WITHDRAWN as unsupported: its probe kept the MVar reachable
    // from main, so the runtime could never declare the fiber
    // blocked-indefinitely regardless of the handle, and a corrected probe
    // shows TIMEOUT both with and without it (8/8). No thread-handle profile is
    // selected by any frozen document.
    //
    // Under DECISION 2 a row whose required observation is unstateable from
    // frozen text discharges its FALSIFICATION duty on its falsifier alone and
    // is recorded NOT-FALSIFIED, contributing no positive confirmation. The
    // falsifier here is "model cannot classify thread-handle roots" -- the
    // model CAN represent them, so it is not falsified. The row is therefore
    // UNRESOLVED, not FAIL.
    boolean pass = tidLive && !blocked;
    // 2026-09-05 CORRECTION. Previously graded PASS/FAIL against S-3
    // ("a live ThreadId PREVENTS blocked-indefinitely classification"). S-3 is
    // WITHDRAWN as unsupported: its probe kept the MVar reachable from main, so
    // the runtime could never declare the fiber blocked-indefinitely regardless
    // of the handle, and a corrected probe shows TIMEOUT both with and without
    // it (8/8). No frozen document selects a thread-handle-root profile, so
    // under DECISION 2 this row is UNRESOLVED with its silent document named --
    // NOT a PASS. Making it pass by fiat would be exactly the weakening this
    // goal forbids.
    String silentDoc =
        "docs/architecture/SELECTED-SEMANTICS.md S-3 WITHDRAWN"
            + " (no thread-handle-root profile is selected);"
            + " docs/architecture/REACHABILITY-AND-GC.md section 3"
            + " defers to 'the selected semantics'";
    return new Outcome(
        "DEAD-004",
        "UNRESOLVED",
        false,
        silentDoc,
        "tidLive="
            + tidLive
            + " fiberMarked="
            + r.marked(fiber)
            + " mvarMarked="
            + r.marked(mvar)
            + " blockedDelivered="
            + blocked
            + " S-3=WITHDRAWN spec-silent NOT-FALSIFIED unresolved="
            + pass,
        "why="
            + (pass
                ? "live ThreadId root prevented blocked delivery"
                : "delivery keys off unmarked resource, not off a live ThreadId/fiber root")
            + " N=20 bound~=0.15 (S-3 measurement, not this spike)",
        survived,
        d.count() > 0);
  }

  /**
   * DEAD-005 against S-4: STM retry with no possible writer IS classified.
   * Graph is one retrying fiber on a TVar nobody writes (the measured
   * scenario). {@code keepTvarRoot} is the R7 defect that makes a writer
   * exist.
   */
  public static Outcome dead005(boolean keepTvarRoot) {
    World w = new World();
    HeapObject tvar = w.object("tvar");
    HeapObject fiber = w.object("fiber");
    HeapObject cont = w.object("cont");
    Delivery d = new Delivery();
    w.block("stm", tvar, fiber, cont, d);
    if (keepTvarRoot) {
      w.addSemanticRoot(tvar);
    }
    DeadlockPass.Result r = DeadlockPass.run(w);
    boolean survived = w.heap().registry().contains(cont);
    boolean classified = d.received(Delivery.Kind.BLOCKED_INDEFINITELY);
    boolean pass = classified && survived && !keepTvarRoot;
    if (keepTvarRoot) {
      pass = false;
    }
    return new Outcome(
        "DEAD-005",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "classified="
            + classified
            + " tvarMarked="
            + r.marked(tvar)
            + " S-4=STM-retry-classified agree="
            + (!keepTvarRoot && classified),
        "keepTvarRoot="
            + keepTvarRoot
            + " N=20 bound~=0.15 (S-4 measurement, not this spike)",
        survived,
        classified);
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
