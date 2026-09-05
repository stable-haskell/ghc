// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import ghcjvm.reachability.EdgeKind;
import ghcjvm.reachability.HeapObject;
import ghcjvm.reachability.PassResult;
import ghcjvm.reachability.SemanticPass;
import java.util.ArrayDeque;
import java.util.HashSet;
import java.util.Set;

/**
 * Wait-resource half of REACHABILITY-AND-GC.md §5, on top of the shipped
 * {@link SemanticPass} (true semantic roots + weaks). Administrative
 * blocked-fiber/continuation Java fields are not initial mark roots.
 */
public final class DeadlockPass {
  public static final class Options {
    /**
     * DEAD-001 R7 defect: treat physically retained continuations as
     * semantic roots and follow ADMIN_ONLY continuation→resource fields
     * as STRONG. Makes the MVar look independently reachable.
     */
    public boolean continuationJavaRoot;

    /** DEAD-003 R7 defect: do not mark waiters when the resource is live. */
    public boolean ignoreWaitEdge;

    /** DEAD-008 R7 defect: do not enumerate the native-frame table. */
    public boolean skipNativeRegistry;

    /**
     * DEAD-004 R7 defect: classify on unmarked resource alone, ignoring
     * whether the fiber/TSO is still reachable (the old predicate).
     */
    public boolean resourceOnlyDeadlock;

    public static Options correct() {
      return new Options();
    }
  }

  public static final class Result {
    private final Set<HeapObject> marked;
    private final int rounds;
    private final int blockedDeliveries;

    Result(Set<HeapObject> marked, int rounds, int blockedDeliveries) {
      this.marked = marked;
      this.rounds = rounds;
      this.blockedDeliveries = blockedDeliveries;
    }

    public boolean marked(HeapObject o) {
      return marked.contains(o);
    }

    public Set<HeapObject> markedSet() {
      return Set.copyOf(marked);
    }

    public int rounds() {
      return rounds;
    }

    public int blockedDeliveries() {
      return blockedDeliveries;
    }
  }

  private DeadlockPass() {}

  public static Result run(World world) {
    return run(world, Options.correct());
  }

  public static Result run(World world, Options opt) {
    if (!opt.skipNativeRegistry) {
      for (NativeFrame n : world.natives()) {
        world.addSemanticRoot(n.frame());
      }
    }

    PassResult base = SemanticPass.run(world.heap());
    Set<HeapObject> marked = new HashSet<>(base.markedSet());

    if (opt.continuationJavaRoot) {
      for (WaitRecord w : world.waits()) {
        trace(w.continuation(), marked, true);
      }
    }

    int extra = 0;
    boolean changed = true;
    while (changed) {
      extra++;
      if (extra > SemanticPass.MAX_ROUNDS) {
        throw new IllegalStateException("wait-resource rounds exceeded " + extra);
      }
      changed = false;
      if (opt.ignoreWaitEdge) {
        continue;
      }
      for (WaitRecord w : world.waits()) {
        if (marked.contains(w.resource()) && !marked.contains(w.fiber())) {
          trace(w.fiber(), marked, opt.continuationJavaRoot);
          changed = true;
        }
      }
    }

    int blocked = 0;
    for (WaitRecord w : world.waits()) {
      boolean deliver;
      if (opt.ignoreWaitEdge) {
        // Defect: treat an unmarked waiter as deadlocked even if the
        // resource is a true root (DEAD-003 falsifier).
        deliver = !marked.contains(w.fiber());
      } else if (opt.resourceOnlyDeadlock) {
        // Defect: the old predicate. Resource unreachability is treated
        // as sufficient, so a live ThreadId/TSO does not suppress delivery.
        deliver = !marked.contains(w.resource());
      } else {
        // Resource unreachability is necessary but not sufficient.
        // Classification happens iff the TSO/fiber is also unreachable.
        deliver = !marked.contains(w.resource()) && !marked.contains(w.fiber());
      }
      if (deliver) {
        // Compete with WaitRecord.tryWake() on the same WaitState.
        if (w.takeDeadlock()) {
          if (w.delivery().offer(Delivery.Kind.BLOCKED_INDEFINITELY)) {
            blocked++;
          }
        }
      }
    }
    return new Result(marked, base.rounds() + extra, blocked);
  }

  static void trace(HeapObject start, Set<HeapObject> marked, boolean followAdmin) {
    ArrayDeque<HeapObject> work = new ArrayDeque<>();
    work.add(start);
    while (!work.isEmpty()) {
      HeapObject o = work.removeFirst();
      if (!marked.add(o)) {
        continue;
      }
      for (HeapObject.Edge e : o.edges()) {
        if (e.kind() == EdgeKind.STRONG
            || (followAdmin && e.kind() == EdgeKind.ADMIN_ONLY)) {
          work.add(e.target());
        }
      }
    }
  }
}
