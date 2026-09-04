// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import ghcjvm.reachability.EdgeKind;
import ghcjvm.reachability.HeapObject;
import ghcjvm.reachability.PassResult;
import ghcjvm.reachability.SemanticPass;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * Wait-resource half of REACHABILITY-AND-GC.md §5, plus SELECTED-SEMANTICS
 * S-2 (one participant in a closed unmarked cycle) and S-3 (a live
 * ThreadId/fiber root suppresses blocked-indefinitely delivery).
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

    /** S-2 R7 defect: deliver to every unmarked-resource waiter. */
    public boolean deliverAllUnmarked;

    /** S-3 R7 defect: ignore live ThreadId/fiber roots when delivering. */
    public boolean ignoreThreadHandleRoot;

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
    List<WaitRecord> chosen = chooseClassified(world, marked, opt);
    for (int i = 0; i < chosen.size(); i++) {
      WaitRecord w = chosen.get(i);
      if (w.takeDeadlock()) {
        if (w.delivery().offer(Delivery.Kind.BLOCKED_INDEFINITELY)) {
          blocked++;
        }
      }
    }
    return new Result(marked, base.rounds() + extra, blocked);
  }

  /**
   * S-3: a waiter whose fiber is already marked (live ThreadId/handle or
   * wait-edge from a live resource) is not classified.
   * S-2: in a connected component of size ≥ 2, only the last waiter in
   * {@link World#waits()} insertion order is classified (deterministic).
   * Size-1 components (DEAD-001, DEAD-005) classify that waiter.
   */
  static List<WaitRecord> chooseClassified(
      World world, Set<HeapObject> marked, Options opt) {
    List<WaitRecord> waits = world.waits();
    List<Integer> eligible = new ArrayList<>();
    for (int i = 0; i < waits.size(); i++) {
      WaitRecord w = waits.get(i);
      boolean deliver;
      if (opt.ignoreWaitEdge) {
        deliver = !marked.contains(w.fiber());
      } else {
        boolean resourceDead = !marked.contains(w.resource());
        boolean fiberLive = marked.contains(w.fiber());
        if (opt.ignoreThreadHandleRoot) {
          deliver = resourceDead;
        } else {
          deliver = resourceDead && !fiberLive;
        }
      }
      if (deliver) {
        eligible.add(i);
      }
    }
    List<WaitRecord> out = new ArrayList<>();
    if (opt.deliverAllUnmarked || opt.ignoreWaitEdge) {
      for (int k = 0; k < eligible.size(); k++) {
        out.add(waits.get(eligible.get(k)));
      }
      return out;
    }
    boolean[] seen = new boolean[eligible.size()];
    for (int e = 0; e < eligible.size(); e++) {
      if (seen[e]) {
        continue;
      }
      List<Integer> comp = new ArrayList<>();
      ArrayDeque<Integer> dq = new ArrayDeque<>();
      dq.add(e);
      seen[e] = true;
      while (!dq.isEmpty()) {
        int u = dq.removeFirst();
        comp.add(eligible.get(u));
        for (int v = 0; v < eligible.size(); v++) {
          if (seen[v]) {
            continue;
          }
          if (linked(waits.get(eligible.get(u)), waits.get(eligible.get(v)))) {
            seen[v] = true;
            dq.add(v);
          }
        }
      }
      int maxIdx = comp.get(0);
      for (int c = 1; c < comp.size(); c++) {
        if (comp.get(c) > maxIdx) {
          maxIdx = comp.get(c);
        }
      }
      out.add(waits.get(maxIdx));
    }
    return out;
  }

  /** Undirected wait-for link: one waiter physically holds the other's resource. */
  static boolean linked(WaitRecord a, WaitRecord b) {
    return holds(a, b.resource()) || holds(b, a.resource());
  }

  static boolean holds(WaitRecord w, HeapObject resource) {
    return hasEdgeTo(w.continuation(), resource) || hasEdgeTo(w.fiber(), resource);
  }

  static boolean hasEdgeTo(HeapObject from, HeapObject target) {
    List<HeapObject.Edge> edges = from.edges();
    for (int i = 0; i < edges.size(); i++) {
      if (edges.get(i).target() == target) {
        return true;
      }
    }
    return false;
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
