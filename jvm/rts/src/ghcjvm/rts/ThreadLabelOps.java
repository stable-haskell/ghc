// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Fork-family ops home (ADR 0023, label/binding rows): {@code labelThread#},
 * {@code threadLabel#}, and {@code isCurrentThreadBound#}.
 *
 * <p>Pinned shapes ({@code primops/vendor/primops.txt.pp:3323-3349}): {@code
 * labelThread# :: ThreadId# -> ByteArray# -> State# RealWorld -> State#
 * RealWorld} ("Set the label of the given thread. The ByteArray# should
 * contain a UTF-8-encoded string."); {@code threadLabel# :: ThreadId# ->
 * State# RealWorld -> (# State# RealWorld, Int#, ByteArray# #)} ("Morally of
 * type {@code ThreadId# -> IO (Maybe ByteArray#)}, with a {@code 1#} tag
 * denoting {@code Just}."); {@code isCurrentThreadBound# :: State# RealWorld
 * -> (# State# RealWorld, Int# #)}. All three are out-of-line concurrency
 * primops; only {@code threadLabel#} is side-effect free.
 *
 * <p>Label L1 alias (ADR 0023 decision 4; {@code ThreadLabels.c:24-61}):
 * {@link #setLabel} stores the caller's {@link ByteArray} carrier on
 * {@link Fiber#label} BY REFERENCE (no copy, no NUL requirement, no UTF-8
 * validation — the encoding note is a caller obligation, stored opaquely).
 * Observable post-label mutation of the array through the caller's retained
 * reference is native-faithful, not a defect. Unset is null; there is no
 * unset primop, so a null carrier refuses rather than silently unsetting.
 *
 * <p>Get shape (ADR 0023 decision 4): {@link #label} performs one volatile
 * acquire read and returns the carrier or null (unset). The single call is
 * the atomic snapshot: the codegen tag ({@code 1#} Just / {@code 0#}
 * Nothing, null payload) derives from that one reference, so a concurrent
 * relabel can never tear the pair. Never payload-copies ({@link
 * ByteArray#payload} is not a snapshot path) and never retains beyond the
 * returned reference: semantic retention of a (possibly DONE) fiber's label
 * is the pass's conditional edge (ADR 0023 H3; {@code Scav.c:137-138}), not
 * this read.
 *
 * <p>Binding (ADR 0023 decision 5): {@link #isCurrentThreadBound} reads
 * {@link Fiber#osBound} only (pinned {@code tso->bound != NULL}), never
 * {@link Fiber#capabilityLocked} — a {@code forkOn#} child reports
 * locked-affine but NOT OS-bound. Fork children are always unbound; a
 * startup root's binding is explicit per construction path ({@link
 * Scheduler#newRoot}), currently false everywhere (recorded deviation
 * D-STARTUP-BIND from a native threaded main, which is bound).
 *
 * <p>Ordering (ADR 0023 H4 label row): the volatile set is
 * release-or-stronger and the get is acquire; plain field access needs no
 * {@link RtsLock#LOCK} (unlike the memo's double-checked miss path). The
 * bound read is a plain field load of construction-published state.
 *
 * <p>Null policy (the {@link ThreadOps#status} precedent): a null holder or
 * fiber fails closed with {@link NullPointerException}; generated code never
 * passes null. Foreign-memo corruption surfaces from {@link ThreadId}
 * before these entries run.
 *
 * <p>Dead-TSO policy (pixel w188-05): {@link #label} stays readable on DONE
 * fibers (the H3 retained-DONE-label edge); {@link #setLabel} fails closed
 * with {@link IllegalStateException} on a DONE fiber instead of writing
 * into a terminated TSO whose label no observer can consume.
 *
 * <p>B3 inline budget: See Note [B3 ThrowTo-Stm Inline Budget] in {@link
 * Stm}. Refusal allocation lives in the shared {@link #rejectNull} builder;
 * messages verbatim, verdicts unchanged.
 *
 * <p>Note [ThreadId Holder Check/Use Atomicity]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Every holder consumer that checks {@code retired} and then reads or
 * writes {@code holder.fiber} state must do the check and the use inside
 * ONE short {@link RtsLock#LOCK} section: retirement at carrier check-in
 * ({@code Scheduler.maybeRecycleCarrier}) and shell checkout
 * ({@code Scheduler.forkConfigured}) mutate {@code retired}, the
 * retirement watermark, and every fiber field only under that lock, so a
 * locked check-and-use resolves either wholly before retirement (live
 * generation, no recycle can interleave) or wholly after it
 * (authentic-retired: frozen terminal snapshot, or refusal for mutators).
 * An unlocked {@code retired} check followed by a fiber access can
 * straddle a recycle and read or write the replacement generation. The
 * lock is the established middle node ({@code commitLock -> RtsLock ->
 * edge}); sections here are a handful of plain field accesses (no
 * allocation, no blocking, no callback into guest code), and the
 * reentrant monitor keeps callers already holding the lock safe. The one
 * long operation, stack cloning, cannot hold the lock across delivery:
 * it takes a {@code holderPins} pin under the lock instead (See Note
 * [ThreadId Lifetime Retirement] in {@link ThreadId}), which declines
 * pooling until the clone is delivered. A holder with {@code retired}
 * set but outside its fiber's watermark ({@code isAuthenticRetiredFor})
 * is forged: readers refuse rather than trust its snapshot or the live
 * fiber; mutators refuse as before.
 */
public final class ThreadLabelOps {
  private ThreadLabelOps() {}

  /**
   * Cold refusal builder (See Note [B3 ThrowTo-Stm Inline Budget] in {@link
   * Stm}): the exception object lives out of line so hot entries pay zero
   * {@code new} on the success path. Message verbatim.
   */
  private static NullPointerException rejectNull(String what) {
    return new NullPointerException(what);
  }

  /**
   * Cold dead-thread refusal builder (same B3 discipline): the message
   * lives out of line so the live set path pays zero concats. Verbatim.
   */
  private static IllegalStateException refuseDeadThread() {
    return new IllegalStateException("ThreadLabelOps.setLabel: dead thread");
  }

  /**
   * {@code labelThread#}: alias the caller's carrier onto the holder's
   * fiber (volatile release store). Relabel replaces; no copy, no
   * validation. Refuses a DONE fiber: relabeling a terminated TSO is a
   * caller bug with no live observer, so it fails closed instead of
   * silently writing dead state.
   */
  public static void setLabel(ThreadId holder, ByteArray label) {
    if (holder == null) {
      throw rejectNull("ThreadLabelOps.setLabel holder");
    }
    if (label == null) {
      throw rejectNull("ThreadLabelOps.setLabel label");
    }
    Fiber f = holder.fiber;
    if (f == null) {
      throw rejectNull("ThreadLabelOps.setLabel fiber");
    }
    // Check-and-use atomicity (See Note [ThreadId Holder Check/Use
    // Atomicity] above): the DONE/retired verdict and the label store are
    // one RtsLock section, so the write can never land on a recycled
    // replacement generation.
    synchronized (RtsLock.LOCK) {
      if (holder.retired || f.state == FiberState.DONE) {
        // Retired stale generation: writing would land on the replacement
        // thread (See Note [ThreadId Lifetime Retirement] in ThreadId).
        throw refuseDeadThread();
      }
      f.label = label;
    }
  }

  /**
   * {@code threadLabel#}: the holder's label carrier, or null when unset
   * (one volatile acquire read; the codegen {@code 0#/1#} tag derives
   * from this reference). Readable on DONE fibers (the H3
   * retained-DONE-label edge keeps the carrier alive through a reached
   * holder).
   */
  public static ByteArray label(ThreadId holder) {
    if (holder == null) {
      throw rejectNull("ThreadLabelOps.label holder");
    }
    Fiber f = holder.fiber;
    if (f == null) {
      throw rejectNull("ThreadLabelOps.label fiber");
    }
    // Check-and-use atomicity (See Note [ThreadId Holder Check/Use
    // Atomicity] above): snapshot-vs-live verdict and the read are one
    // RtsLock section.
    synchronized (RtsLock.LOCK) {
      if (holder.isAuthenticRetiredFor(f)) {
        // Frozen terminal label (See Note [ThreadId Lifetime Retirement] in
        // ThreadId): never leak the replacement generation's label.
        return holder.terminalLabel;
      }
      if (holder.retired) {
        throw refuseUnauthenticRetired();
      }
      return f.label;
    }
  }

  /**
   * Cold unauthentic-retired refusal (B3 discipline): a holder claiming
   * retirement outside its fiber's watermark is forged; neither its frozen
   * snapshot nor the live (possibly replacement) fiber may be trusted.
   */
  private static IllegalStateException refuseUnauthenticRetired() {
    return new IllegalStateException(
        "ThreadLabelOps.label: retired ThreadId# holder is not authentic-retired for its fiber");
  }

  /**
   * {@code isCurrentThreadBound#}: {@code 1L} when the running fiber is
   * OS-bound, {@code 0L} otherwise. Reads {@code osBound} only, on any
   * fiber state (a plain field load; pinned binding is not state-gated).
   */
  public static long isCurrentThreadBound(Fiber current) {
    if (current == null) {
      throw rejectNull("ThreadLabelOps.isCurrentThreadBound fiber");
    }
    return current.osBound ? 1L : 0L;
  }

  /**
   * {@code rtsSupportsBoundThreads} (foreign, nullary over the state
   * token): target-defined {@code 0} (false). No bound-task machinery
   * exists yet (D-STARTUP-BIND: startup passes unbound, fork children
   * are always unbound, forkOS is unimplemented), so claiming support
   * would invite bound-thread paths the RTS cannot honor; GHC callers
   * take the non-bound path. Revisit if bound-task machinery lands.
   * Native GHC (threaded RTS) returns true: the divergence is the
   * recorded target-defined gap, not an oracle mismatch.
   */
  public static long rtsSupportsBoundThreads() {
    return 0L;
  }

  /**
   * {@code rts_isThreaded} (foreign, nullary over the state token):
   * target-defined {@code 1} (true). Every Haskell thread runs on this
   * threaded RTS (see {@code MallocOps.invokeForeign}, which answers the
   * same row identically on the plan path). Pure, errno untouched, no
   * park. See Note [W250 Fcntl Open] in PosixFdOps.
   */
  public static long rtsIsThreaded() {
    return 1L;
  }
}
