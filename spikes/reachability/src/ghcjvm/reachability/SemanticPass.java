// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

import java.util.ArrayDeque;
import java.util.HashSet;
import java.util.Set;

/**
 * RTS semantic-reachability pass over ordinary Java objects.
 *
 * Administrative Java references (the heap registry, weak-record fields)
 * are not inserted into the initial mark set. Ephemeron values are
 * activated only when their key is already marked (see
 * docs/architecture/REACHABILITY-AND-GC.md §5).
 *
 * Frozen bounds from oracle/0001/contract.json: 1024 rounds, 10000 objects.
 *
 * Not {@link java.lang.ref.WeakReference}: that would be INADMISSIBLE as
 * ephemeron proof.
 */
public final class SemanticPass {
  public static final int MAX_ROUNDS = 1024;
  public static final int MAX_OBJECTS = 10000;

  private SemanticPass() {}

  public static PassResult run(Heap heap) {
    return run(heap, false, MAX_ROUNDS, true, false);
  }

  /**
   * @param countAdminAsSemantic defect injection for R7: treat admin-retained
   *     objects as true semantic roots. Must make inactive ephemeron cycles
   *     appear live (HRP-004).
   */
  public static PassResult run(Heap heap, boolean countAdminAsSemantic) {
    return run(heap, countAdminAsSemantic, MAX_ROUNDS, true, false);
  }

  /**
   * @param reactivateClearedIfKeyMarked S-1 / HRP-006 R7 defect: a cleared
   *     record whose key is later marked becomes retrievable again.
   */
  public static PassResult run(
      Heap heap, boolean countAdminAsSemantic, boolean reactivateClearedIfKeyMarked) {
    return run(heap, countAdminAsSemantic, MAX_ROUNDS, true, reactivateClearedIfKeyMarked);
  }

  /**
   * At most {@code maxScans} walks of the weak list. {@code maxScans == 1}
   * is the HRP-003 one-pass probe: with reverse-inserted weaks it must miss
   * v2. Does not throw on a partial mark set.
   */
  public static PassResult runWeakScans(Heap heap, int maxScans, boolean clearInactive) {
    return run(heap, false, maxScans, clearInactive, false);
  }

  private static PassResult run(
      Heap heap,
      boolean countAdminAsSemantic,
      int maxScans,
      boolean clearInactive,
      boolean reactivateClearedIfKeyMarked) {
    if (heap.registry().size() > MAX_OBJECTS) {
      throw new IllegalStateException("HRP max objects exceeded: " + heap.registry().size());
    }
    for (HeapObject o : heap.registry()) {
      for (HeapObject.Edge e : o.edges()) {
        if (e.kind() == EdgeKind.UNCLASSIFIED) {
          throw new UnclassifiedFieldException(o, e);
        }
      }
    }

    Set<HeapObject> marked = new HashSet<>();
    for (HeapObject r : heap.semanticRoots()) {
      traceStrong(r, marked);
    }
    if (countAdminAsSemantic) {
      for (HeapObject r : heap.adminRetained()) {
        traceStrong(r, marked);
      }
    }

    int scans = 0;
    boolean changed = true;
    while (changed && scans < maxScans) {
      scans++;
      changed = false;
      for (WeakRecord w : heap.weaks()) {
        if (w.state() != WeakRecord.State.ACTIVE) {
          continue;
        }
        // 2026-09-05 (A-09). Was `marked.contains(w.key()) &&
        // !marked.contains(w.value())`, the literal reading of the section 5
        // pseudocode. That conjunct is anti-monotone and the finalizer
        // activation sits inside it, so with no fixed enumeration order the
        // pass was non-confluent: whether a finalizer was activated depended on
        // the order weak records happened to be visited. REACHABILITY-AND-GC.md
        // section 5 has been amended to the key-conditioned reading, on the
        // grounds that section 4 classes value and finalizer as ONE class
        // ("conditional value/finalizer") and that the pseudocode is a
        // self-declared hypothesis yielding to that normative classification.
        //
        // Progress is now measured on the conditional targets rather than on
        // the value alone, so the loop still terminates: a round is productive
        // only when it actually marks something new.
        if (marked.contains(w.key())) {
          boolean anyUnmarked =
              !marked.contains(w.value())
                  || (w.finalizer() != null && !marked.contains(w.finalizer()));
          if (anyUnmarked) {
            traceStrong(w.value(), marked);
            if (w.finalizer() != null) {
              traceStrong(w.finalizer(), marked);
            }
            changed = true;
          }
        }
      }
    }
    if (changed && maxScans >= MAX_ROUNDS) {
      throw new IllegalStateException("HRP max fixed-point rounds exceeded: " + scans);
    }

    if (clearInactive) {
      for (WeakRecord w : heap.weaks()) {
        if (w.state() == WeakRecord.State.ACTIVE && !marked.contains(w.key())) {
          w.clearOnce();
        }
      }
    }
    if (reactivateClearedIfKeyMarked) {
      for (WeakRecord w : heap.weaks()) {
        if (w.state() == WeakRecord.State.CLEARED && marked.contains(w.key())) {
          w.reactivateForR7();
        }
      }
    }
    return new PassResult(marked, scans);
  }

  private static void traceStrong(HeapObject start, Set<HeapObject> marked) {
    ArrayDeque<HeapObject> work = new ArrayDeque<>();
    work.add(start);
    while (!work.isEmpty()) {
      HeapObject o = work.removeFirst();
      if (!marked.add(o)) {
        continue;
      }
      for (HeapObject.Edge e : o.edges()) {
        if (e.kind() == EdgeKind.STRONG) {
          work.add(e.target());
        }
      }
    }
  }
}
