// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import ghcjvm.reachability.EdgeKind;
import ghcjvm.reachability.HeapObject;
import ghcjvm.reachability.WeakRecord;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Executable DEAD-001..008. DEAD-002/005 against S-2/S-4. DEAD-004
 * against the measured observation tidLive=true → blockedDelivered=false.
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
    out.add(dead004(false));
    out.add(dead005(false));
    out.add(dead006(false));
    out.add(dead007(false));
    out.add(dead008(false));
    out.add(dead009());
    out.add(dead010());
    out.add(dead011());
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
   * DEAD-002 against S-2: a mutual blocked cycle classifies EVERY participant.
   *
   * <p>CORRECTED 2026-09-05. This javadoc previously read "classifies ONE
   * fiber, not both", which was the FALSE form of S-2. Its probe forked AND
   * waited inside the same function, so no cycle ever existed and the outcome
   * it claimed to observe was unobservable by construction. The corrected
   * measurement is {@code classifiedCount=2}, 10/10, and the assertion below
   * tests for 2. See docs/architecture/SELECTED-SEMANTICS.md S-2.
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

  /**
   * DEAD-009 (R05): a weak whose key is reachable ONLY through a wait edge.
   *
   * <p>The composition defect. {@code SemanticPass.run} completes -- including
   * clearing every ACTIVE weak whose key is unmarked -- BEFORE the wait-resource
   * loop discovers additional semantic roots. Waiter discovery never reactivates
   * what that clear already destroyed, so a weak key that is genuinely reachable
   * via a live resource is cleared as though it were garbage.
   *
   * <p>Shape: {@code mvar} is a semantic root; {@code fiber} waits on it and is
   * reachable only by the wait edge; a weak record keys on {@code fiber}. The
   * pass must mark {@code fiber} AND leave the weak ACTIVE.
   */
  public static Outcome dead009() {
    World w = new World();
    HeapObject mvar = w.object("mvar");
    HeapObject fiber = w.object("fiber");
    HeapObject cont = w.object("cont");
    HeapObject value = w.object("weak-value");
    Delivery d = new Delivery();
    w.block("w", mvar, fiber, cont, d);
    w.addSemanticRoot(mvar);
    WeakRecord weak = w.heap().weak("weak-on-fiber", fiber, value, null);

    DeadlockPass.Result r = DeadlockPass.run(w, DeadlockPass.Options.correct());

    boolean fiberMarked = r.marked(fiber);
    boolean stillActive = weak.state() == WeakRecord.State.ACTIVE;
    // L4, review round 1: these two were hardcoded true where every other case
    // computes them, so the row asserted an outcome it never measured.
    boolean survived = w.heap().registry().contains(cont);
    boolean canReceive = d.offer(Delivery.Kind.ASYNC);
    boolean pass = fiberMarked && stillActive && survived && canReceive;
    return new Outcome(
        "DEAD-009",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "fiberMarkedViaWaitEdge=" + fiberMarked + " weakStillActive=" + stillActive,
        "weakState=" + weak.state() + " clearCount=" + weak.clearCount(),
        survived,
        canReceive);
  }

  /**
   * DEAD-010 (R05 / H2): a waiter on a weak's VALUE, one edge beyond DEAD-009.
   *
   * <p>{@code REACHABILITY-AND-GC.md} §5 puts weak activation and waiter tracing
   * in one {@code repeat … until not changed} loop. Running them in sequence is
   * a different computation: a weak key marked by a wait edge never had its
   * value traced, so the record stayed ACTIVE with its value treated as garbage
   * and a waiter on that value received a false BLOCKED_INDEFINITELY.
   *
   * <p>DEAD-009 cannot see this: it checks {@code weak.state()} and
   * {@code marked(fiber)} and never looks at the value.
   *
   * <p>Shape: {@code mvar} is a root; {@code fiber} waits on it, so it is marked
   * only by the wait edge; a weak keys on {@code fiber} with value {@code val};
   * {@code fiber2} waits on {@code val}.
   */
  public static Outcome dead010() {
    World w = new World();
    HeapObject mvar = w.object("mvar");
    HeapObject fiber = w.object("fiber");
    HeapObject cont = w.object("cont");
    HeapObject val = w.object("weak-value");
    HeapObject fiber2 = w.object("fiber2");
    HeapObject cont2 = w.object("cont2");
    Delivery d1 = new Delivery();
    Delivery d2 = new Delivery();
    w.block("w1", mvar, fiber, cont, d1);
    w.block("w2", val, fiber2, cont2, d2);
    w.addSemanticRoot(mvar);
    WeakRecord weak = w.heap().weak("weak-on-fiber", fiber, val, null);

    DeadlockPass.Result r = DeadlockPass.run(w, DeadlockPass.Options.correct());

    boolean fiberMarked = r.marked(fiber);
    boolean valueMarked = r.marked(val);
    boolean fiber2Marked = r.marked(fiber2);
    boolean falseBlocked = d2.received(Delivery.Kind.BLOCKED_INDEFINITELY);
    boolean active = weak.state() == WeakRecord.State.ACTIVE;
    boolean survived = w.heap().registry().contains(cont2);
    boolean canReceive = d2.offer(Delivery.Kind.ASYNC);
    boolean pass = fiberMarked && active && valueMarked && fiber2Marked
        && !falseBlocked && survived && canReceive;
    return new Outcome(
        "DEAD-010",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "fiberMarked=" + fiberMarked
            + " weakActive=" + active
            + " valueMarked=" + valueMarked
            + " waiterOnValueMarked=" + fiber2Marked
            + " falseBlocked=" + falseBlocked,
        "weakState=" + weak.state() + " deliveries2=" + d2.count(),
        survived,
        canReceive);
  }

  /**
   * DEAD-011 (R05 / H2): the POSITIVE control for the deferred clear.
   *
   * <p>The review found that deleting {@code clearInactiveAgainst} left every
   * deadlock case green: DEAD-009 and DEAD-010 both assert a weak is NOT
   * cleared, so nothing in the suite could tell the repair apart from never
   * clearing at all. A weak whose key is genuinely unreachable -- not a root,
   * not a wait resource, not a waiter, reachable from nothing -- must still be
   * cleared exactly once after the joint fixed point completes.
   */
  public static Outcome dead011() {
    World w = new World();
    HeapObject mvar = w.object("mvar");
    HeapObject fiber = w.object("fiber");
    HeapObject cont = w.object("cont");
    HeapObject garbage = w.object("garbage-key");
    HeapObject garbageVal = w.object("garbage-value");
    Delivery d = new Delivery();
    w.block("w", mvar, fiber, cont, d);
    w.addSemanticRoot(mvar);
    WeakRecord dead = w.heap().weak("weak-on-garbage", garbage, garbageVal, null);

    DeadlockPass.Result r = DeadlockPass.run(w, DeadlockPass.Options.correct());

    boolean keyUnreachable = !r.marked(garbage);
    boolean cleared = dead.state() == WeakRecord.State.CLEARED;
    boolean once = dead.clearCount() == 1;
    boolean survived = w.heap().registry().contains(cont);
    boolean canReceive = d.offer(Delivery.Kind.ASYNC);
    boolean pass = keyUnreachable && cleared && once && survived && canReceive;
    return new Outcome(
        "DEAD-011",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "unreachableKeyMarked=" + !keyUnreachable
            + " cleared=" + cleared
            + " clearedExactlyOnce=" + once,
        "weakState=" + dead.state() + " clearCount=" + dead.clearCount(),
        survived,
        canReceive);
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
   * DEAD-004. Measured observation: tidLive=true → blockedDelivered=false.
   * A user-reachable ThreadId is a true semantic root for its fiber.
   * Resource unreachability is necessary, not sufficient.
   * {@code resourceOnly} reintroduces the old resource-only predicate (R7).
   */
  public static Outcome dead004(boolean resourceOnly) {
    World w = new World();
    HeapObject mvar = w.object("mvar");
    HeapObject fiber = w.object("fiber");
    HeapObject cont = w.object("cont");
    HeapObject threadId = w.object("threadId");
    threadId.addEdge(EdgeKind.STRONG, fiber);
    Delivery d = new Delivery();
    w.block("w", mvar, fiber, cont, d);
    w.addSemanticRoot(threadId);
    DeadlockPass.Options opt = DeadlockPass.Options.correct();
    opt.resourceOnlyDeadlock = resourceOnly;
    DeadlockPass.Result r = DeadlockPass.run(w, opt);
    boolean survived = w.heap().registry().contains(cont);
    boolean tidLive = r.marked(threadId);
    boolean blocked = d.received(Delivery.Kind.BLOCKED_INDEFINITELY);
    // 2026-09-05 REPAIR. This read `... && !blocked && !resourceOnly`. The
    // trailing conjunct made the STATUS a function of the INJECTED FLAG rather
    // than of the measurement, which is the same defect class c85a4aa swept out
    // of spikes/classfile. With it, neutralising the injected defect while
    // leaving the flag set still produced status=FAIL, still printed "R7
    // observed FAIL of DEAD-004 (blockedDelivered=true)" on a run that observed
    // blockedDelivered=false, and still gave r7_unseen=0 at exit 0: the control
    // could not be made to miss. The status is now decided only by what was
    // measured. The other rows carried the same shape (`&& !naive`,
    // `&& !unbounded`, `&& !keepTvarRoot`, `&& !skipRegistry`) and are repaired
    // the same way; `make negative` re-observes every one of them failing on
    // its own measured falsifier.
    boolean pass = tidLive && r.marked(fiber) && !blocked;
    return new Outcome(
        "DEAD-004",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "tidLive="
            + tidLive
            + " fiberMarked="
            + r.marked(fiber)
            + " mvarMarked="
            + r.marked(mvar)
            + " blockedDelivered="
            + blocked,
        "defectResourceOnlyDeadlock="
            + resourceOnly
            + " why="
            + (blocked
                ? "resource-only delivery ignored a live ThreadId/TSO root"
                : "live ThreadId marked the fiber; resource unmarked is not sufficient")
            + " N=20 bound~=0.15 (DEAD-004 thread-handle measurement, not this spike)",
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
    // 2026-09-05. `&& !keepTvarRoot` and the flag override below made the
    // status a function of the injected flag, not of the measurement. Removed;
    // the R7 row still fails, on tvarMarked=true / classified=false.
    boolean pass = classified && survived;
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
    // 2026-09-05. `!naive &&` removed: the status must come from bad/lost/
    // notReceived, not from the flag that injected the defect.
    boolean pass = bad == 0 && survived && received;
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
    // 2026-09-05. `!unbounded &&` removed: see DEAD-004.
    boolean pass = bad == 0 && !anyLost;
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
    // 2026-09-05. `!skipRegistry &&` and the flag override below removed: see
    // DEAD-004. The R7 row still fails, on resourceLive=false /
    // prematureDead=true.
    boolean pass = enumerable && resourceLive && !prematureDead && survived;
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
