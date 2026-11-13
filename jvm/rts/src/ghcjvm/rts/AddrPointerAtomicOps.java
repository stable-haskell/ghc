// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.lang.invoke.VarHandle;
import java.nio.ByteOrder;
import java.util.LinkedHashMap;
import java.util.Map;

/**
 * Pointer-cell-aware atomic pointer CAS and exchange on {@code Addr}
 * ({@code atomicCasAddrAddr#}, {@code atomicExchangeAddrAddr#}; table rows
 * 608 {@code CasAddrOp_Addr} and 606 {@code InterlockedExchange_Addr}).
 *
 * <p>Each op is one atomic F-A2-word RMW on the 8-byte lane at the base
 * token, performed atomically with its pointer-cell publication under the
 * source monitor — the same lock {@link NativePointerStoreOps} holds for a
 * plain typed store — and under the allocation's storage-only gate inside
 * it (Goal 0024 narrow-Addr gate). The raw {@code VarHandle} RMW ({@code
 * compareAndExchange} / {@code getAndSet} on the little-endian long lane)
 * stays the single linearization point; the conditional table publication
 * joins its critical section, so no typed writer (plain store, CAS, or
 * exchange) and no overlapping participating atomic of any width can
 * interleave between the RMW and the publish. A blind post-CAS table write
 * would be insufficient: it reorders against the next RMW and loses exactly
 * the coherence this class exists to provide.
 *
 * <p>Winner/loser rule: a CAS that wins on the raw comparison, and every
 * exchange, publishes the update exactly as the plain typed store would —
 * a native non-null update installs {@code (target, offset, bits)} over
 * the lane (overlapping records replaced, unrelated records preserved
 * verbatim), while a {@code nullAddr#} or pure update releases the lane's
 * record (the table reference returns to null when empty). A CAS that
 * loses on the raw comparison publishes nothing. The witness always
 * decodes against the pre-RMW table acquired in the same critical
 * section — the entry live at the RMW instant — so the returned {@code
 * Addr} keeps the prior owner even though the table now retains the new
 * target: the zero word maps to {@code nullAddr#}, a registered cell
 * whose stored expected bits equal BOTH the witness and the live target
 * address reconstructs to {@code nativeAddr(target, targetOff)}, and
 * anything else refuses loud. No carrier is ever invented: there is no
 * {@code long}-to-{@code Addr} conversion on any path, and pure-nonzero
 * words (which no registration can name) refuse at decode exactly as
 * they do for {@code readAddrOffAddr#}.
 *
 * <p>Read discipline: inside the critical section the raw word is already
 * committed before the table reference is published (raw-first /
 * table-second, as in the plain store), so the existing lock-free reader
 * edge ({@link Addr#readAddrOff(long)} acquires the table before the raw
 * load) is intact: a quiescent typed readback after a successful op
 * always decodes the published update, while a read racing a writer may
 * honestly refuse stale — the same race a plain typed store already
 * admits. No sequence number or re-validation loop is used, deliberately:
 * the raw RMW is irrevocable, so an optimistic publish that failed
 * re-validation could not unswap the word (retrying the raw op would
 * apply the swap twice). Pessimistic mutual exclusion on the existing
 * source monitor plus the storage-only gate beneath it is the correct
 * extension; the critical sections hold no other lock (never the target's),
 * and the gate is always a leaf, so no new deadlock cycle exists.
 *
 * <p>Lane guards (NATIVE-only, open owner, 8-aligned absolute address, full
 * 8-byte cell in span, span checks mirroring {@code Addr.atomicLane});
 * read-only storage refuses explicitly (mirroring {@link
 * NarrowAddrCasOps}), since a pointer store must never reach a frozen
 * segment. Native alignment is absolute ({@code
 * segment.baseAddress()+token} with checked addition, overflow refused),
 * not relative: a sliced or borrowed owner with a misaligned base accepts
 * a nonaligned relative token whose absolute address is aligned, and
 * refuses an aligned relative token (including token 0) whose absolute
 * address is misaligned. Update value words mirror the plain pointer
 * store exactly ({@code wordBits} shape, span-checked target offset,
 * overflow-checked addition): static-literal, closed-owner, and
 * out-of-span values refuse before the RMW, and storing a pure-nonzero
 * word releases the lane's record exactly like {@link
 * OffAddrPointerOps#writeAddrOff}, so a later pointer-typed load refuses
 * honestly.
 *
 * <p>Lifted cells (F-STAB): a lane whose {@code [token, token+8)} range
 * intersects any registered lifted cell refuses BEFORE the atomic op via
 * {@code refuseIfLiftedIntersect} — no silent lifted-cell overwrite — and
 * the decode re-applies the {@code readAddrOff} cross-kind range check
 * before the zero rule. Adjacent cells ({@code token +/- 8}, disjoint
 * ranges) and disjoint cells proceed; the op touches exactly its 8-byte
 * lane. Closed base owners refuse pre-store; a closed decode target, a
 * table entry removed by a replacing install, or a witness that no longer
 * matches the registered bits refuse at decode with the {@code readAddrOff}
 * message shapes.
 *
 * <p>Refusal timing asymmetry (explicit): guard refusals (profile, span,
 * alignment, read-only, lifted intersect, null/static/closed/out-of-span
 * values) all happen before any atomic op, so the cell is untouched.
 * Witness-decode refusals happen AFTER the single atomic op: a refused
 * exchange has already committed the update word and its publication
 * (like a {@code writeAddrOffAddr#} whose word a later load rejects),
 * and a CAS whose raw words matched has already committed too; only a
 * CAS that lost on the raw comparison is guaranteed store-free (no raw
 * change and no publication). The committed word is always exactly the
 * update value's machine word, and the committed record always matches
 * it, so later loads stay honest (accept if registered, refuse if not).
 *
 * <p>Ordering: one {@code VarHandle} volatile RMW ({@code
 * compareAndExchange} / {@code getAndSet}) on the little-endian long
 * lane — the same handle shape as the frozen word lane — inside the
 * source monitor and the storage gate beneath it (added monitor
 * acquire/release per {@link AtomicStorage}); the F-A2 table acquire is
 * the release/acquire publication edge of the immutable-table discipline.
 * Participating word/narrow atomics share the gate, so overlapping widths
 * linearize. Inherited UNQUALIFIED races: owner close racing the op from
 * another thread, unsynchronized raw-native mutation versus the table (D5
 * raw/native-sharing boundary), and the setup-time full-table {@code
 * installPointerCells} racing any concurrent typed op (a replacing install
 * by design, never for concurrent use).
 */
public final class AddrPointerAtomicOps {
  /** Aligned little-endian long handle: pointer-word atomics (word-lane shape). */
  private static final VarHandle VH_PTR_ATOMIC =
      ValueLayout.JAVA_LONG.withOrder(ByteOrder.LITTLE_ENDIAN).varHandle();

  private AddrPointerAtomicOps() {}

  /**
   * Native {@code atomicCasAddrAddr#}: single-witness compare-and-swap of
   * the pointer word; returns the decoded prior pointer.
   *
   * <p>A raw win publishes the update's cell atomically with the RMW, so a
   * later typed load reads the new target back; a raw loss publishes
   * nothing and the witness decodes against the live table.
   */
  public static Addr casAddr(Addr address, Addr expected, Addr update) {
    return rmw(address, expected, update, "atomicCasAddrAddr#", true);
  }

  /**
   * Native {@code atomicExchangeAddrAddr#}: unconditional pointer-word
   * swap; returns the decoded prior pointer.
   *
   * <p>Always publishes the update's cell (or releases the lane's record
   * for a null/pure update) atomically with the swap.
   */
  public static Addr exchangeAddr(Addr address, Addr update) {
    return rmw(address, null, update, "atomicExchangeAddrAddr#", false);
  }

  /**
   * A validated update word: the raw bits to swap in plus, for native
   * values, the target/offset the winning publication must record. Pure
   * values carry no target (no record published, as in the plain store).
   */
  private record UpdateWord(long bits, NativeSegment target, long targetOffset) {}

  /**
   * One atomic step — raw RMW plus conditional table publication — under
   * the source monitor. Pre-lock work is dispatch-only (null/profile
   * checks over final fields to locate the source owner); every guard and
   * the value-word computation run inside the source critical section,
   * while the pre-RMW table acquire, the single volatile RMW, the
   * winner's publication, and the witness decode additionally run inside
   * the storage gate beneath it, so the decode observes the entry that
   * was live at the RMW instant and neither a typed writer nor an
   * overlapping participating atomic can interleave.
   * {@code expected} is null for the exchange shape.
   */
  private static Addr rmw(
      Addr address, Addr expected, Addr update, String op, boolean compareAndSwap) {
    if (address == null) {
      throw new IllegalStateException("REFUSED: " + op + " on null Addr");
    }
    if (address.profile() == Addr.Profile.STATIC) {
      throw new IllegalStateException("REFUSED: " + op + " on a static Addr# byte region");
    }
    if (address.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: wrong-profile Addr op: have " + address.profile() + " want NATIVE");
    }
    if (!(address.owner instanceof NativeSegment preSeg) || preSeg.isClosed()) {
      throw new IllegalStateException("REFUSED: native Addr owner closed or missing");
    }
    NativeSegment src = preSeg;
    synchronized (src) {
      // Re-check under the monitor: close() takes this same monitor, so a
      // source that is open here stays open through the RMW.
      if (src.isClosed()) {
        throw new IllegalStateException("REFUSED: native Addr owner closed or missing");
      }
      long size = src.byteSize();
      if (address.token < 0 || address.token > size - 8) {
        throw new IndexOutOfBoundsException(op + " lane out of span: " + address.token);
      }
      // Native alignment is absolute (baseAddress()+token), not relative:
      // a sliced/borrowed owner may carry a misaligned base, so token&7
      // decides wrongly in both directions. Checked addition: an
      // overflowing absolute address refuses instead of wrapping to a
      // seemingly aligned lane.
      final long absolute;
      try {
        absolute = Math.addExact(src.baseAddress(), address.token);
      } catch (ArithmeticException overflow) {
        throw new IndexOutOfBoundsException(op + " absolute address overflow");
      }
      if ((absolute & 7L) != 0) {
        throw new IndexOutOfBoundsException(op + " absolute address is not 8-byte aligned");
      }
      if (src.segment().isReadOnly()) {
        throw new IllegalStateException("REFUSED: " + op + " on read-only native storage");
      }
      if (compareAndSwap && expected == null) {
        throw new IllegalStateException("REFUSED: " + op + " with null expected Addr");
      }
      if (update == null) {
        throw new IllegalStateException("REFUSED: " + op + " with null value Addr");
      }
      // Pre-store lifted guard: an overlapping write would leave a ghost
      // carrier where GHC observes the new bytes. Adjacent/disjoint pass.
      address.refuseIfLiftedIntersect(op, address.token, 8);
      long expectBits = compareAndSwap ? valueBits(expected, op) : 0L;
      UpdateWord uw = updateWord(update, op);
      // Storage gate inside the source monitor (Goal 0024 narrow-Addr
      // gate): the pre-RMW table acquire, the single raw RMW, the
      // winner's publication, and the witness decode against that original
      // table all run inside it, so no overlapping participating atomic
      // (any width, either entrypoint) can interleave.
      synchronized (src.atomicStorage().gate()) {
        // Pre-RMW table: the entries live at the RMW instant. The witness
        // decodes against exactly this table, so the returned Addr keeps
        // the prior owner while the table retains the new target.
        NativeSegment.PointerCellTable pre = src.pointerCells();
        final long witness;
        final boolean won;
        if (compareAndSwap) {
          witness = (long) VH_PTR_ATOMIC.compareAndExchange(
              src.segment(), address.token, expectBits, uw.bits);
          won = (witness == expectBits);
        } else {
          witness = (long) VH_PTR_ATOMIC.getAndSet(src.segment(), address.token, uw.bits);
          won = true;
        }
        if (won) {
          publishAfterRmw(src, address.token, uw, pre);
        }
        return decodeWitness(address, witness, pre, op);
      }
    }
  }

  /**
   * Machine word of a pointer value: absolute address for native values,
   * identity token for pure values. Static-literal and closed-owner
   * values refuse inside {@code wordBits} (the plain-pointer-store rule).
   * Used for the CAS expectation, which is only ever compared, never
   * published.
   */
  private static long valueBits(Addr value, String op) {
    if (value == null) {
      throw new IllegalStateException("REFUSED: " + op + " with null value Addr");
    }
    return value.wordBits();
  }

  /**
   * Machine word plus publishable cell of the update value. Native values
   * mirror the plain typed store exactly: the target must be open, its
   * offset in {@code [0, size]}, and the absolute address
   * overflow-checked. Pure values carry their identity token with no
   * target (the winning publication releases the lane's record, as in
   * the plain store). Static-literal and closed-owner values refuse
   * before the RMW.
   */
  private static UpdateWord updateWord(Addr update, String op) {
    if (update.profile() == Addr.Profile.PURE) {
      return new UpdateWord(update.token, null, 0L);
    }
    // NATIVE-or-STATIC: wordBits refuses static literals and closed
    // owners with the plain-store message shapes.
    update.wordBits();
    NativeSegment target = (NativeSegment) update.owner;
    long targetOffset = update.token;
    long targetSize = target.byteSize();
    if (targetOffset < 0 || targetOffset > targetSize) {
      throw new IndexOutOfBoundsException(
          op + " target offset out of span: " + targetOffset);
    }
    final long bits;
    try {
      bits = Math.addExact(target.baseAddress(), targetOffset);
    } catch (ArithmeticException e) {
      throw new IllegalStateException("REFUSED: " + op + " target address overflow");
    }
    return new UpdateWord(bits, target, targetOffset);
  }

  /**
   * Winner's publication: rebuild the immutable table from the pre-RMW
   * table (identical to the live table — no typed writer could interleave
   * under the source monitor), dropping records overlapping the lane and
   * installing the update's cell for a native non-null value. Null and
   * pure updates release the lane's record; an emptied table publishes as
   * null. The raw word is already committed, so this preserves the
   * raw-first / table-second reader edge. Call only under the monitor,
   * only on a win.
   */
  private static void publishAfterRmw(
      NativeSegment src, long at, UpdateWord uw, NativeSegment.PointerCellTable pre) {
    Map<Long, NativeSegment.PointerCell> next = new LinkedHashMap<>();
    if (pre != null) {
      for (Map.Entry<Long, NativeSegment.PointerCell> entry : pre.cells().entrySet()) {
        long other = entry.getKey();
        if (at >= other + 8 || other >= at + 8) {
          next.put(entry.getKey(), entry.getValue());
        }
      }
    }
    if (uw.target != null && uw.bits != 0L) {
      next.put(at, new NativeSegment.PointerCell(uw.target, uw.targetOffset, uw.bits));
    }
    src.setPointerCells(
        next.isEmpty() ? null : new NativeSegment.PointerCellTable(Map.copyOf(next)));
  }

  /**
   * Decodes the RMW witness exactly like {@link Addr#readAddrOff(long)}
   * with the witnessed bits in place of a fresh load and the pre-RMW
   * table in place of a fresh acquire: lifted cross-kind range check
   * before the zero rule, zero to {@code nullAddr#}, registered-cell
   * lookup, closed-target and target-span checks, and registered-bits
   * equality against both the witness and the live target address.
   * Anything unregistered refuses; no Addr is fabricated. Decoding
   * against the pre-RMW table (not the just-published one) keeps the
   * prior owner on the returned witness.
   */
  private static Addr decodeWitness(
      Addr address, long witness, NativeSegment.PointerCellTable pre, String op) {
    NativeSegment src = (NativeSegment) address.owner;
    if (src.isClosed()) {
      throw new IllegalStateException("REFUSED: " + op + " native Addr owner closed or missing");
    }
    long at = address.token;
    NativeSegment.StablePtrCellTable lifted = src.liftedCells();
    if (lifted != null) {
      for (long other : lifted.cells().keySet()) {
        if (at < other + 8 && other < at + 8) {
          throw new IllegalStateException(
              "REFUSED: " + op + " intersecting a lifted StablePtr cell at " + other);
        }
      }
    }
    if (witness == 0L) {
      return Addr.nullAddr();
    }
    NativeSegment.PointerCell cell = pre == null ? null : pre.cells().get(at);
    if (cell == null) {
      throw new IllegalStateException("REFUSED: " + op + " unregistered pointer cell at " + at);
    }
    NativeSegment target = cell.target();
    if (target.isClosed()) {
      throw new IllegalStateException("REFUSED: " + op + " target closed");
    }
    long targetSize = target.byteSize();
    long targetOff = cell.targetOffset();
    if (targetOff < 0 || targetOff > targetSize) {
      throw new IllegalStateException(
          "REFUSED: " + op + " target offset out of span: " + targetOff);
    }
    long current;
    try {
      current = Math.addExact(target.baseAddress(), targetOff);
    } catch (ArithmeticException e) {
      throw new IllegalStateException("REFUSED: " + op + " target address overflow");
    }
    if (witness != cell.expectedBits() || witness != current) {
      throw new IllegalStateException(
          "REFUSED: " + op + " stale or unregistered pointer word at " + at);
    }
    return Addr.nativeAddr(target, targetOff);
  }
}
