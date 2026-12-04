// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Builds a {@link RootSnapshot} from live scheduler state (Goal 0024
 * weak family, coordinator-owned). Enumerates every registered fiber
 * (DONE included for inbox-target resolution), projects each fiber's
 * pending-async queue into supplied exceptions (the builder fails
 * closed on under-supply), and supplies stable pointers, CAF cells,
 * program statics, inbox messages plus in-flight throwTo requests,
 * and recorded spark payloads.
 *
 * <p>Fail-closed supply rules: no attached program aborts the
 * snapshot (statics would be missing); threadId-kept fibers are
 * empty because no {@code ThreadId} RTS type exists yet (nothing can
 * hold such a handle); RTS roots are empty because no retained RTS
 * root set exists (raised values travel with their fibers); native
 * frames are empty because no native-frame table exists in this
 * profile (NIO waiters park as blocked fibers and are covered
 * fiber-side).
 *
 * <p>Call only with the world stopped at a GC safe point: the
 * single-cap owner at the BLOCK boundary first. The inbox copy and
 * registry enumeration take {@link RtsLock#LOCK}; per-fiber capture
 * in the builder is lock-free by the stopped-world contract. The
 * multi-cap handshake makes this a real stop later.
 */
public final class WeakSnapshotTaker {
  private WeakSnapshotTaker() {}

  /**
   * Cold per-fiber pending-async supply (B3): the queue-to-list projection
   * lives out of line so {@link #take} stays small enough for C2 to inline.
   * Fibers with no pending async (the common shape) supply the shared empty
   * list instead of a fresh ArrayList per fiber; the builder copies either
   * way, so behavior is identical.
   */
  private static void supplyPending(RootSnapshot.Builder b, Fiber f) {
    List<AsyncReq> pend = f.pendingAsyncSnapshot();
    if (pend.isEmpty()) {
      b.pendingExceptions(f, List.of());
      return;
    }
    ArrayList<HsException> exns = new ArrayList<>(pend.size());
    for (AsyncReq r : pend) {
      exns.add(r.exception);
    }
    b.pendingExceptions(f, exns);
  }

  public static RootSnapshot take(Scheduler s) throws RootSnapshot.SnapshotFailedException {
    if (s == null) {
      throw new IllegalArgumentException("scheduler");
    }
    List<Fiber> fibers;
    List<Message> inbox = new ArrayList<>();
    synchronized (RtsLock.LOCK) {
      fibers = s.fibersSnapshot();
      for (Capability c : s.caps) {
        inbox.addAll(c.inbox);
      }
      inbox.addAll(s.throwToPendingSnapshot());
    }
    RootSnapshot.Builder b = new RootSnapshot.Builder();
    for (Fiber f : fibers) {
      b.addFiber(f);
      supplyPending(b, f);
    }
    b.stablePtrs(StableTable.RUNTIME.livePtrs());
    b.cafs(CafRegistry.RUNTIME.cellsSnapshot());
    Linker program = s.programLinker();
    if (program == null) {
      throw new RootSnapshot.SnapshotFailedException("no program attached");
    }
    b.statics(program.staticsSnapshot());
    b.rtsRoots(List.of());
    b.inbox(inbox);
    // Production keeps stay empty: retention flows only from reached holders
    // through the pass's typed holder edge, never the registry or memos (H3).
    b.threadIdKeeps(List.of());
    b.nativeFrames(List.of());
    b.sparks(s.sparks.thunksSnapshot());
    return b.build();
  }
}
