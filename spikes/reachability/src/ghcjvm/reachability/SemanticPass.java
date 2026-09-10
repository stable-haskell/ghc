// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * RTS semantic-reachability pass over ordinary Java objects.
 *
 * Administrative Java references (the heap registry, weak-record fields,
 * declared administrative roots, ADMIN_ONLY edges) are not inserted into the
 * initial mark set and are not followed. Ephemeron values are activated only
 * when their key is already marked (see docs/architecture/REACHABILITY-AND-GC.md
 * section 5, as amended 2026-09-05 by A-09).
 *
 * Frozen bounds from oracle/0001/contract.json: 1024 rounds, 10000 objects.
 *
 * Not {@link java.lang.ref.WeakReference}: that would be INADMISSIBLE as
 * ephemeron proof.
 *
 * <p>Every deviation from the specified pass is a {@link Defect} passed in as
 * data. The shipped path is {@code Set.of()}; nothing in this file branches on
 * anything else.
 */
public final class SemanticPass {
  public static final int MAX_ROUNDS = 1024;
  public static final int MAX_OBJECTS = 10000;

  private SemanticPass() {}

  public static PassResult run(Heap heap) {
    return run(heap, Set.of());
  }

  /**
   * @param countAdminAsSemantic defect injection for R7: treat admin-retained
   *     objects as true semantic roots. Must make inactive ephemeron cycles
   *     appear live (HRP-004).
   */
  public static PassResult run(Heap heap, boolean countAdminAsSemantic) {
    return run(heap, countAdminAsSemantic ? Set.of(Defect.ADMIN_ROOTS_SEMANTIC) : Set.of());
  }

  /**
   * @param reactivateClearedIfKeyMarked S-1 / HRP-006 R7 defect: a cleared
   *     record whose key is later marked becomes retrievable again.
   */
  public static PassResult run(
      Heap heap, boolean countAdminAsSemantic, boolean reactivateClearedIfKeyMarked) {
    Set<Defect> d = new HashSet<>();
    if (countAdminAsSemantic) {
      d.add(Defect.ADMIN_ROOTS_SEMANTIC);
    }
    if (reactivateClearedIfKeyMarked) {
      d.add(Defect.REACTIVATE_CLEARED_IF_KEY_MARKED);
    }
    return run(heap, d);
  }

  /** The pass to the full fixed point under the given R7 defect set. */
  public static PassResult run(Heap heap, Set<Defect> defects) {
    int scans = defects.contains(Defect.SINGLE_WEAK_SCAN) ? 1 : MAX_ROUNDS;
    boolean enforce = !defects.contains(Defect.SINGLE_WEAK_SCAN);
    return run(heap, defects, scans, true, enforce);
  }

  /**
   * The pass with the fixed point declared to fit in {@code maxRounds}. Throws
   * when it does not. This is the entry point that exercises the round cap on a
   * graph small enough to stay inside the contract's chain bound, so the cap is
   * an assertion rather than an unexercised {@code throw}.
   */
  public static PassResult runBounded(Heap heap, int maxRounds, Set<Defect> defects) {
    return run(heap, defects, maxRounds, true, true);
  }

  /**
   * At most {@code maxScans} walks of the weak list. {@code maxScans == 1}
   * is the HRP-003 one-pass probe: with reverse-inserted weaks it must miss
   * v2. Does not throw on a partial mark set.
   */
  public static PassResult runWeakScans(Heap heap, int maxScans, boolean clearInactive) {
    return runWeakScans(heap, maxScans, clearInactive, Set.of());
  }

  /** {@link #runWeakScans(Heap, int, boolean)} under an R7 defect set. */
  public static PassResult runWeakScans(
      Heap heap, int maxScans, boolean clearInactive, Set<Defect> defects) {
    return run(heap, defects, maxScans, clearInactive, false);
  }

  /**
   * Mark only: compute reachability WITHOUT clearing any weak record.
   *
   * <p>R05, Goal 0021. A caller that discovers further semantic roots after the
   * mark phase -- {@code DeadlockPass} discovers them through wait-resource
   * edges -- cannot use {@link #run(Heap)}, because that clears every ACTIVE
   * weak whose key is unmarked before the caller has finished deciding what is
   * reachable. Clearing is irreversible, so the later discovery cannot undo it
   * and a genuinely reachable key stays cleared.
   *
   * <p>This is NOT {@code Defect.NEVER_CLEAR}: that flag exists to reintroduce a
   * defect for falsification and never clears at all. This defers the clear to
   * the caller, which must then call {@link #clearInactiveAgainst}.
   */
  public static PassResult markOnly(Heap heap) {
    return run(heap, Set.of(), MAX_ROUNDS, false, true);
  }

  /**
   * One round of weak value/finalizer activation against a caller's mark set.
   *
   * <p>H2, Goal 0021 review. {@code REACHABILITY-AND-GC.md} §5 puts weak
   * activation and waiter tracing inside ONE {@code repeat … until not changed}
   * loop. {@link #markOnly} runs the weak fixed point to completion first, so a
   * weak key that only becomes marked LATER -- through a caller's wait-resource
   * edge -- never has its value or finalizer traced. The key is then live and
   * the record ACTIVE while its value is treated as garbage, which can hand a
   * waiter on that value a false BLOCKED_INDEFINITELY.
   *
   * <p>Deferring the clear (this goal's first R05 repair) did not fix that: it
   * stopped a reachable key being cleared, and left the value unmarked.
   *
   * @return whether this round marked anything new, so the caller can iterate
   *     its own edges and this one to a joint fixed point.
   */
  public static boolean activateWeaksAgainst(Heap heap, Set<HeapObject> marked) {
    boolean changed = false;
    for (WeakRecord w : heap.weaks()) {
      if (w.state() != WeakRecord.State.ACTIVE) {
        continue;
      }
      if (!marked.contains(w.key())) {
        continue;
      }
      boolean anyUnmarked =
          !marked.contains(w.value())
              || (w.finalizer() != null && !marked.contains(w.finalizer()));
      if (anyUnmarked) {
        int before = marked.size();
        traceStrong(w.value(), marked, false);
        if (w.finalizer() != null) {
          traceStrong(w.finalizer(), marked, false);
        }
        changed |= marked.size() > before;
      }
    }
    return changed;
  }

  /**
   * Clear every ACTIVE weak whose key is absent from {@code marked}.
   *
   * <p>The deferred half of {@link #markOnly}. {@code marked} must be the
   * caller's FINAL reachability answer, after every root it intends to add.
   */
  public static void clearInactiveAgainst(Heap heap, Set<HeapObject> marked) {
    for (WeakRecord w : heap.weaks()) {
      if (w.state() == WeakRecord.State.ACTIVE && !marked.contains(w.key())) {
        w.clearOnce();
      }
    }
  }

  private static PassResult run(
      Heap heap,
      Set<Defect> defects,
      int maxScans,
      boolean clearInactive,
      boolean enforceRoundCap) {
    if (!defects.contains(Defect.NO_OBJECT_CAP) && heap.registry().size() > MAX_OBJECTS) {
      throw new IllegalStateException("HRP max objects exceeded: " + heap.registry().size());
    }
    if (!defects.contains(Defect.IGNORE_UNCLASSIFIED)) {
      for (HeapObject o : heap.registry()) {
        for (HeapObject.Edge e : o.edges()) {
          if (e.kind() == EdgeKind.UNCLASSIFIED) {
            throw new UnclassifiedFieldException(o, e);
          }
        }
      }
    }

    boolean followAdmin = defects.contains(Defect.FOLLOW_ADMIN_EDGES_AS_STRONG);
    Set<HeapObject> marked = new HashSet<>();
    for (HeapObject r : heap.semanticRoots()) {
      traceStrong(r, marked, followAdmin);
    }
    if (defects.contains(Defect.ADMIN_ROOTS_SEMANTIC)) {
      for (HeapObject r : heap.adminRetained()) {
        traceStrong(r, marked, followAdmin);
      }
    }
    if (defects.contains(Defect.ADMIN_ROOTS_IN_MARK_SET)) {
      for (HeapObject r : heap.adminRoots()) {
        traceStrong(r, marked, followAdmin);
      }
    }
    if (defects.contains(Defect.WEAK_FIELDS_ARE_SEMANTIC_ROOTS)) {
      for (WeakRecord w : heap.weaks()) {
        traceStrong(w.key(), marked, followAdmin);
        traceStrong(w.value(), marked, followAdmin);
        if (w.finalizer() != null) {
          traceStrong(w.finalizer(), marked, followAdmin);
        }
      }
    }

    int scans = 0;
    boolean changed = true;
    while (changed && scans < maxScans) {
      scans++;
      changed = false;
      for (WeakRecord w : weakOrder(heap, defects)) {
        if (w.state() != WeakRecord.State.ACTIVE
            && !defects.contains(Defect.PROCESS_CLEARED_RECORDS)) {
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
        // The literal reading is retained as Defect.LITERAL_VALUE_ONLY_GUARD so
        // that HRP-A09 can be seen to fail under it (R7).
        if (marked.contains(w.key())) {
          boolean anyUnmarked =
              defects.contains(Defect.LITERAL_VALUE_ONLY_GUARD)
                  ? !marked.contains(w.value())
                  : !marked.contains(w.value())
                      || (w.finalizer() != null && !marked.contains(w.finalizer()));
          if (anyUnmarked) {
            // Progress is measured on the mark set itself rather than on the
            // guard, so the loop terminates for every defect combination and
            // still records exactly the rounds the specified pass records: for
            // the shipped path `anyUnmarked` implies at least one new mark, so
            // this is the same predicate.
            int before = marked.size();
            if (!defects.contains(Defect.DROP_VALUE_ACTIVATION)) {
              traceStrong(w.value(), marked, followAdmin);
            }
            if (w.finalizer() != null && !defects.contains(Defect.DROP_FINALIZER_ACTIVATION)) {
              traceStrong(w.finalizer(), marked, followAdmin);
            }
            changed |= marked.size() > before;
          }
        }
      }
    }
    if (changed && enforceRoundCap && !defects.contains(Defect.NO_ROUND_CAP)) {
      throw new IllegalStateException("HRP max fixed-point rounds exceeded: " + scans);
    }

    if (clearInactive && !defects.contains(Defect.NEVER_CLEAR)) {
      for (WeakRecord w : heap.weaks()) {
        if (defects.contains(Defect.REPEAT_FINALIZATION)) {
          if (!marked.contains(w.key())) {
            w.clearRepeatForR7();
          }
        } else if (w.state() == WeakRecord.State.ACTIVE && !marked.contains(w.key())) {
          w.clearOnce();
        }
      }
    }
    if (defects.contains(Defect.REACTIVATE_CLEARED_IF_KEY_MARKED)) {
      for (WeakRecord w : heap.weaks()) {
        if (w.state() == WeakRecord.State.CLEARED && marked.contains(w.key())) {
          w.reactivateForR7();
        }
      }
    }
    return new PassResult(marked, scans);
  }

  /**
   * Section 5 fixes no enumeration order for {@code allActiveWeakRecords}, so
   * both of these are conforming. HRP-A09 runs the same graph under both and
   * requires the same answer.
   */
  private static List<WeakRecord> weakOrder(Heap heap, Set<Defect> defects) {
    if (!defects.contains(Defect.REVERSE_WEAK_ORDER)) {
      return heap.weaks();
    }
    List<WeakRecord> ws = new ArrayList<>(heap.weaks());
    Collections.reverse(ws);
    return ws;
  }

  private static void traceStrong(HeapObject start, Set<HeapObject> marked, boolean followAdmin) {
    ArrayDeque<HeapObject> work = new ArrayDeque<>();
    work.add(start);
    while (!work.isEmpty()) {
      HeapObject o = work.removeFirst();
      if (!marked.add(o)) {
        continue;
      }
      for (HeapObject.Edge e : o.edges()) {
        if (e.kind() == EdgeKind.STRONG || (followAdmin && e.kind() == EdgeKind.ADMIN_ONLY)) {
          work.add(e.target());
        }
      }
    }
  }
}
