// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.VarHandle;
import java.nio.ByteOrder;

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

  /*
   * Note [Pointer-CAS Monitor Closure]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The whole step below runs with {@code synchronized (src)} held
   * continuously from the authoritative open check through the witness
   * decode, and {@link NativeSegment#close} (like every lifecycle mutation
   * of the source) takes that same monitor. A second closed check later in
   * the section therefore cannot observe a different verdict: between the
   * two checks no close can interleave. The single check plus the two
   * {@code segment()} reads (the view field is {@code final}) are hoisted
   * into locals, and the one-shot update word rides in locals instead of a
   * box, so the RMW path allocates nothing and re-reads nothing on top of
   * the frozen guard sequence. The witness decode reuses the hoisted owner
   * and token as parameters for the same reason. Refusal messages, guard
   * order, table publication, and decode rules are untouched.
   *
   * <p>Note [B3 Primops-CAS Inline Budget]: every refusal diagnostic
   * concatenation in {@code rmw} and {@code decodeWitness} lives in the
   * cold builders at the bottom of this file, so the hot RMW entries carry
   * zero {@code invokedynamic} string concatenation and stay within HotSpot
   * C2's {@code FreqInlineSize} budget. Messages are byte-identical to the
   * pre-B3 inline strings; VarHandle ordering, the storage gate, and the
   * winner/loser publication rule are untouched. The decode-time lifted scan
   * additionally skips on the one-volatile-read {@code hasLiftedCells}
   * guard (the same W13-3 fast path the pre-RMW guard uses), so buffers
   * with no lifted table pay no map walk.
   */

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
      throw refuseNullAddr(op);
    }
    if (address.profile() == Addr.Profile.STATIC) {
      throw refuseStaticRegion(op);
    }
    if (address.profile() != Addr.Profile.NATIVE) {
      throw refuseWrongProfile(op, address.profile());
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
      // See Note [Pointer-CAS Monitor Closure]: final fields hoisted once.
      final long at = address.token;
      if (at < 0 || at > size - 8) {
        throw failLaneSpan(op, at);
      }
      // Native alignment is absolute (baseAddress()+token), not relative:
      // a sliced/borrowed owner may carry a misaligned base, so token&7
      // decides wrongly in both directions. Checked addition: an
      // overflowing absolute address refuses instead of wrapping to a
      // seemingly aligned lane.
      final long absolute;
      try {
        absolute = Math.addExact(src.baseAddress(), at);
      } catch (ArithmeticException overflow) {
        throw failAbsoluteOverflow(op);
      }
      if ((absolute & 7L) != 0) {
        throw failUnalignedAbsolute(op);
      }
      // See Note [Pointer-CAS Monitor Closure]: the view field is final.
      final MemorySegment seg = src.segment();
      if (seg.isReadOnly()) {
        throw refuseReadOnly(op);
      }
      // B3 split: the value-word computation plus the gated commit live in
      // rmwTail so this entry keeps its inline budget. The source monitor
      // stays held across the call (same thread, same section), so guard
      // order, gate nesting, and the single linearization point are
      // unchanged; locals ride as parameters, never a box.
      return rmwTail(src, seg, at, address, expected, update, op, compareAndSwap);
    }
  }

  /**
   * Gated tail of {@link #rmw} (B3 inline-budget split): value guards, the
   * validated update-word computation, and the storage-gated commit.
   * Runs under the caller's {@code synchronized (src)} section — the source
   * monitor stays held across the call — with the storage gate nested
   * beneath it exactly as before. Refusal order and messages are unchanged.
   */
  private static Addr rmwTail(
      NativeSegment src,
      MemorySegment seg,
      long at,
      Addr address,
      Addr expected,
      Addr update,
      String op,
      boolean compareAndSwap) {
    if (compareAndSwap && expected == null) {
      throw refuseNullExpected(op);
    }
    if (update == null) {
      throw refuseNullValue(op);
    }
    // Pre-store lifted guard: an overlapping write would leave a ghost
    // carrier where GHC observes the new bytes. Adjacent/disjoint pass.
    address.refuseIfLiftedIntersect(op, at, 8);
    long expectBits = compareAndSwap ? valueBits(expected, op) : 0L;
    // See Note [Pointer-CAS Monitor Closure]: the validated update word
    // (the raw bits to swap in plus, for native values, the target/offset
    // the winning publication must record; pure values carry no target,
    // as in the plain store) rides in locals instead of a box —
    // identical computation to the plain pointer store.
    final long uwBits;
    final NativeSegment uwTarget;
    final long uwTargetOffset;
    if (update.profile() == Addr.Profile.PURE) {
      uwBits = update.token;
      uwTarget = null;
      uwTargetOffset = 0L;
    } else {
      // NATIVE-or-STATIC: wordBits refuses static literals and closed
      // owners with the plain-store message shapes.
      update.wordBits();
      uwTarget = (NativeSegment) update.owner;
      uwTargetOffset = update.token;
      long targetSize = uwTarget.byteSize();
      if (uwTargetOffset < 0 || uwTargetOffset > targetSize) {
        throw failUpdateOffsetSpan(op, uwTargetOffset);
      }
      try {
        uwBits = Math.addExact(uwTarget.baseAddress(), uwTargetOffset);
      } catch (ArithmeticException e) {
        throw refuseTargetOverflow(op);
      }
    }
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
        witness = (long) VH_PTR_ATOMIC.compareAndExchange(seg, at, expectBits, uwBits);
        won = (witness == expectBits);
      } else {
        witness = (long) VH_PTR_ATOMIC.getAndSet(seg, at, uwBits);
        won = true;
      }
      if (won) {
        publishAfterRmw(src, at, uwBits, uwTarget, uwTargetOffset, pre);
      }
      // See Note [Pointer-CAS Monitor Closure]: the decode reuses the
      // closed owner and token hoisted above (same monitor, same verdict).
      return decodeWitness(src, at, witness, pre, op);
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
      throw refuseNullValue(op);
    }
    return value.wordBits();
  }

  /**
   * Winner's publication: rebuild the immutable table from the pre-RMW
   * table (identical to the live table — no typed writer could interleave
   * under the source monitor), dropping records overlapping the lane and
   * installing the update's cell for a native non-null value. Null and
   * pure updates release the lane's record; an emptied table publishes as
   * null. The raw word is already committed, so this preserves the
   * raw-first / table-second reader edge. Call only under the monitor,
   * only on a win. The update word rides in locals (see Note
   * [Pointer-CAS Monitor Closure]).
   */
  private static void publishAfterRmw(
      NativeSegment src,
      long at,
      long uwBits,
      NativeSegment uwTarget,
      long uwTargetOffset,
      NativeSegment.PointerCellTable pre) {
    NativeSegment.PointerCell cell =
        (uwTarget != null && uwBits != 0L)
            ? new NativeSegment.PointerCell(uwTarget, uwTargetOffset, uwBits)
            : null;
    src.setPointerCells(NativeSegment.PointerCellTable.putReplacingOverlaps(pre, at, cell));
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
   * prior owner on the returned witness. The closed owner and token ride
   * in as parameters (see Note [Pointer-CAS Monitor Closure]) instead of
   * being re-read: under the same held monitor the verdict cannot have
   * changed, so re-reading would only cost a field load and a checkcast.
   */
  private static Addr decodeWitness(
      NativeSegment src,
      long at,
      long witness,
      NativeSegment.PointerCellTable pre,
      String op) {
    // See Note [Pointer-CAS Monitor Closure]: no second closed check here —
    // decode runs under the same synchronized (src) section as the
    // authoritative check, and close() takes that monitor, so the verdict
    // cannot have changed.
    // See Note [B3 Primops-CAS Inline Budget]: the W13-3 one-volatile-read
    // skip first (plain buffers pay no table read and no map walk); the
    // refusal concatenation lives in cold refuseLiftedRange above.
    if (src.hasLiftedCells()) {
      NativeSegment.StablePtrCellTable lifted = src.liftedCells();
      if (lifted != null) {
        for (long other : lifted.cells().keySet()) {
          if (at < other + 8 && other < at + 8) {
            throw refuseLiftedRange(op, other);
          }
        }
      }
    }
    if (witness == 0L) {
      return Addr.nullAddr();
    }
    NativeSegment.PointerCell cell = pre == null ? null : pre.get(at);
    if (cell == null) {
      throw failUnregisteredCell(op, at);
    }
    NativeSegment target = cell.target();
    if (target.isClosed()) {
      throw refuseTargetClosed(op);
    }
    long targetSize = target.byteSize();
    long targetOff = cell.targetOffset();
    if (targetOff < 0 || targetOff > targetSize) {
      throw failTargetOffsetSpan(op, targetOff);
    }
    long current;
    try {
      current = Math.addExact(target.baseAddress(), targetOff);
    } catch (ArithmeticException e) {
      throw refuseTargetOverflow(op);
    }
    if (witness != cell.expectedBits() || witness != current) {
      throw failStaleWord(op, at);
    }
    return Addr.nativeAddr(target, targetOff);
  }

  // See Note [B3 Primops-CAS Inline Budget]: cold refusal builders. Each is
  // a single throw site reached only on refusal, so the hot RMW entries
  // above carry zero invokedynamic string concatenation. Messages verbatim.

  private static IllegalStateException refuseNullAddr(String op) {
    return new IllegalStateException("REFUSED: " + op + " on null Addr");
  }

  private static IllegalStateException refuseStaticRegion(String op) {
    return new IllegalStateException("REFUSED: " + op + " on a static Addr# byte region");
  }

  private static IllegalStateException refuseWrongProfile(String op, Addr.Profile have) {
    return new IllegalStateException(
        "REFUSED: wrong-profile Addr op: have " + have + " want NATIVE");
  }

  private static IndexOutOfBoundsException failLaneSpan(String op, long at) {
    return new IndexOutOfBoundsException(op + " lane out of span: " + at);
  }

  private static IndexOutOfBoundsException failAbsoluteOverflow(String op) {
    return new IndexOutOfBoundsException(op + " absolute address overflow");
  }

  private static IndexOutOfBoundsException failUnalignedAbsolute(String op) {
    return new IndexOutOfBoundsException(op + " absolute address is not 8-byte aligned");
  }

  private static IndexOutOfBoundsException failUpdateOffsetSpan(String op, long targetOffset) {
    return new IndexOutOfBoundsException(
        op + " target offset out of span: " + targetOffset);
  }

  private static IllegalStateException refuseReadOnly(String op) {
    return new IllegalStateException("REFUSED: " + op + " on read-only native storage");
  }

  private static IllegalStateException refuseNullExpected(String op) {
    return new IllegalStateException("REFUSED: " + op + " with null expected Addr");
  }

  private static IllegalStateException refuseNullValue(String op) {
    return new IllegalStateException("REFUSED: " + op + " with null value Addr");
  }

  private static IllegalStateException refuseTargetOverflow(String op) {
    return new IllegalStateException("REFUSED: " + op + " target address overflow");
  }

  private static IllegalStateException failUnregisteredCell(String op, long at) {
    return new IllegalStateException("REFUSED: " + op + " unregistered pointer cell at " + at);
  }

  private static IllegalStateException refuseTargetClosed(String op) {
    return new IllegalStateException("REFUSED: " + op + " target closed");
  }

  private static IllegalStateException failTargetOffsetSpan(String op, long targetOff) {
    return new IllegalStateException(
        "REFUSED: " + op + " target offset out of span: " + targetOff);
  }

  private static IllegalStateException failStaleWord(String op, long at) {
    return new IllegalStateException(
        "REFUSED: " + op + " stale or unregistered pointer word at " + at);
  }

  /**
   * Lifted-intersect refusal for the decode path (B3: the string
   * concatenation lives out of line so the hot decode carries zero
   * {@code invokedynamic}). Message byte-identical to the pre-B3 inline
   * decode string (kept distinct from the pre-RMW guard's wording).
   */
  private static IllegalStateException refuseLiftedRange(String op, long cell) {
    return new IllegalStateException(
        "REFUSED: " + op + " intersecting a lifted StablePtr cell at " + cell);
  }
}
