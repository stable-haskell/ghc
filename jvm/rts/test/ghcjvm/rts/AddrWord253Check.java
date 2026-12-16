// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Goal0037 addr253 triad: pure-JVM inert Addr# word copies through
 * {@link ByteArrayPointerOps} (upstream CheckBoundsOK pattern).
 *
 * <p>Regression: a {@code 0x7b}-filled mutable ByteArray read with {@code
 * readAddrArray#} at 0 (and the frozen index twin at arbitrary byte
 * offsets) refused with {@code readAddrOffAddr# unregistered pointer cell
 * at 0} before this slice — unpinned first, then pinned. Positive:
 * element and arbitrary-byte-offset loads over the full logical span
 * reinterpret words inertly and store them back to mutable
 * pinned/unpinned carriers byte-exactly, while initialized registered
 * pinned cells (aligned or exact unaligned) keep their exact native
 * provenance. Negative: inert words whose bits collide with a live
 * native handle grant no dereference, numeric, fused/two-lane, FFI or
 * OffAddr authority; pinned stale (zero word included), closed target,
 * lifted-cell and partial-overlap intersections, shape, span and value
 * refusals all fail closed, and inert never replaces a registered cell.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.AddrWord253Check}.
 */
public final class AddrWord253Check {
  private AddrWord253Check() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static void expectMsg(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)
          && failure.getMessage() != null
          && failure.getMessage().contains(cause)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got " + failure, failure);
    }
    throw new AssertionError(
        name + ": expected " + type.getSimpleName() + " caused by '" + cause + "'");
  }

  private static final long WORD_7B = 0x7b7b7b7b7b7b7b7bL;

  private static ByteArray filled(int size, boolean pinned, byte value) {
    ByteArray arr = new ByteArray(size, pinned);
    arr.setRange(0, size, value);
    return arr;
  }

  /**
   * Exact CheckBoundsOK shape: for each size, every valid element index
   * reads the mutable unpinned array, writes the mutable pinned array,
   * and writes the mutable unpinned array from the frozen-unpinned index;
   * every valid (including unaligned) byte offset does the same through
   * the Word8As trio. All bytes are 0x7b, so every word is WORD_7B.
   */
  private static void regression() {
    for (int size : new int[] {0, 1, 4, 8, 24, 32}) {
      ByteArray arrU = filled(size, false, (byte) 123);
      ByteArray arrP = filled(size, true, (byte) 0);
      ByteArray arrF = filled(size, false, (byte) 123).freeze();
      for (long i = 0; i < size / 8; i++) {
        Addr v = ByteArrayPointerOps.readAddrArray(arrU, i);
        check("regression-elem-read-" + size + "-" + i, v.isInertWord() && v.token == WORD_7B);
        ByteArrayPointerOps.writeAddrArray(arrP, i, v);
        Addr fv = ByteArrayPointerOps.indexAddrArray(arrF, i);
        check("regression-elem-index-" + size + "-" + i, fv.isInertWord() && fv.token == WORD_7B);
        ByteArrayPointerOps.writeAddrArray(arrU, i, fv);
        check("regression-elem-bytes-" + size + "-" + i,
            arrP.readInt64((int) (i * 8)) == WORD_7B && arrU.readInt64((int) (i * 8)) == WORD_7B);
      }
      for (long off = 0; off + 8 <= size; off++) {
        Addr v = ByteArrayPointerOps.readWord8ArrayAsAddr(arrU, off);
        check("regression-byte-read-" + size + "-" + off, v.isInertWord() && v.token == WORD_7B);
        ByteArrayPointerOps.writeWord8ArrayAsAddr(arrP, off, v);
        Addr fv = ByteArrayPointerOps.indexWord8ArrayAsAddr(arrF, off);
        check("regression-byte-index-" + size + "-" + off, fv.isInertWord() && fv.token == WORD_7B);
        ByteArrayPointerOps.writeWord8ArrayAsAddr(arrU, off, fv);
        check("regression-byte-copy-" + size + "-" + off, arrP.readInt64((int) off) == WORD_7B);
      }
      check("regression-no-pin-side-effect-" + size, !arrU.isPinned() && !arrF.isPinned());
    }
    // The exact first failure: unpinned read at 0 over 0x7b bytes.
    ByteArray first = filled(32, false, (byte) 123);
    Addr at0 = ByteArrayPointerOps.readAddrArray(first, 0);
    check("regression-at0-0x7b", at0.token == WORD_7B && at0.isInertWord());
    // Pinned twins of the first failure: contents never taken (no owner),
    // contents taken with no table, and the frozen index twin unaligned.
    // Each refused as unregistered before the pinned inert lane.
    ByteArray pinnedFirst = filled(32, true, (byte) 123);
    Addr pAt0 = ByteArrayPointerOps.readAddrArray(pinnedFirst, 0);
    check("regression-pinned-at0-0x7b", pAt0.isInertWord() && pAt0.token == WORD_7B);
    check("regression-pinned-byte-unaligned-1",
        ByteArrayPointerOps.readWord8ArrayAsAddr(pinnedFirst, 1).isInertWord()
            && ByteArrayPointerOps.readWord8ArrayAsAddr(pinnedFirst, 1).token == WORD_7B);
    ByteArray pinnedTaken = filled(32, true, (byte) 123);
    pinnedTaken.mutableContents();
    check("regression-pinned-taken-at0",
        ByteArrayPointerOps.readAddrArray(pinnedTaken, 0).isInertWord());
    ByteArray frozenPinned = filled(32, true, (byte) 123).freeze();
    check("regression-pinned-index-unaligned-3",
        ByteArrayPointerOps.indexWord8ArrayAsAddr(frozenPinned, 3).token == WORD_7B);
  }

  private static long leWord(byte[] b, int off) {
    long w = 0;
    for (int k = 7; k >= 0; k--) {
      w = (w << 8) | (b[off + k] & 0xffL);
    }
    return w;
  }

  /** Valid general/boundary copies, zero rule, provenance, and reboxing. */
  private static void positive() {
    // Distinct bytes: arbitrary byte offsets assemble LE words exactly.
    byte[] pat = new byte[40];
    for (int i = 0; i < pat.length; i++) {
      pat[i] = (byte) (i * 31 + 7);
    }
    ByteArray src = new ByteArray(40);
    for (int i = 0; i < pat.length; i++) {
      src.writeInt8(i, pat[i]);
    }
    ByteArray frozen = filled(40, false, (byte) 0);
    for (int i = 0; i < pat.length; i++) {
      frozen.writeInt8(i, pat[i]);
    }
    ByteArray frozenArr = frozen.freeze();
    ByteArray pinnedDst = new ByteArray(40, true);
    ByteArray pureDst = new ByteArray(40);
    for (long off = 0; off + 8 <= 40; off++) {
      Addr v = ByteArrayPointerOps.readWord8ArrayAsAddr(src, off);
      check("positive-byte-word-" + off, v.token == leWord(pat, (int) off));
      ByteArrayPointerOps.writeWord8ArrayAsAddr(pinnedDst, off, v);
      Addr fv = ByteArrayPointerOps.indexWord8ArrayAsAddr(frozenArr, off);
      check("positive-index-word-" + off, fv.isInertWord() && fv.token == leWord(pat, (int) off));
      ByteArrayPointerOps.writeWord8ArrayAsAddr(pureDst, off, fv);
    }
    boolean bytesOk = true;
    for (int i = 0; i < 40; i++) {
      bytesOk &= pinnedDst.readInt8(i) == pat[i] && pureDst.readInt8(i) == pat[i];
    }
    check("positive-byte-copy-exact", bytesOk && !pureDst.isPinned());
    // Pinned unregistered source: every logical offset, unaligned too,
    // reinterprets inertly and byte-exactly (contents never taken).
    ByteArray pinnedSrc = new ByteArray(40, true);
    for (int i = 0; i < pat.length; i++) {
      pinnedSrc.writeInt8(i, pat[i]);
    }
    boolean pinnedOk = true;
    for (long off = 0; off + 8 <= 40; off++) {
      Addr pv = ByteArrayPointerOps.readWord8ArrayAsAddr(pinnedSrc, off);
      pinnedOk &= pv.isInertWord() && pv.token == leWord(pat, (int) off);
    }
    check("positive-pinned-byte-copy-exact", pinnedOk);
    check("positive-pinned-zero-null",
        ByteArrayPointerOps.readAddrArray(new ByteArray(16, true), 1).eq(Addr.nullAddr()));
    check("positive-pinned-zero-unaligned-null",
        ByteArrayPointerOps.readWord8ArrayAsAddr(new ByteArray(16, true), 3).eq(Addr.nullAddr()));
    // Element view at the last full cell and byte view one past alignment.
    check("positive-last-element",
        ByteArrayPointerOps.readAddrArray(src, 4).token == leWord(pat, 32));
    check("positive-last-byte-off",
        ByteArrayPointerOps.readWord8ArrayAsAddr(src, 32).token == leWord(pat, 32));
    // Zero word maps to nullAddr# on both pure views.
    ByteArray zeros = new ByteArray(16);
    check("positive-zero-elem-null",
        ByteArrayPointerOps.readAddrArray(zeros, 1).eq(Addr.nullAddr()));
    check("positive-zero-byte-null",
        ByteArrayPointerOps.readWord8ArrayAsAddr(zeros, 3).eq(Addr.nullAddr()));
    // 2-lane reboxing and plusAddr# preserve inertness; inert equals inert.
    Addr inert = ByteArrayPointerOps.readAddrArray(src, 1);
    Addr reboxed = Addr.box(inert.owner, inert.token);
    check("positive-rebox-preserves", reboxed.isInertWord() && reboxed.eq(inert));
    Addr moved = inert.plus(8);
    check("positive-plus-preserves",
        moved.isInertWord() && moved.token == inert.token + 8 && !moved.eq(inert));
    check("positive-rebox-plus-lane",
        Addr.box(moved.owner, moved.token).isInertWord());
    // Two-lane plusAddr# keeps the inert owner lane: reboxing the moved
    // offset under the same owner is still inert, never a pure token.
    long movedBits = Addr.plusAddr(inert.owner, inert.token, 8L);
    check("positive-plusaddr-lane-inert",
        Addr.box(inert.owner, movedBits).isInertWord()
            && Addr.box(inert.owner, movedBits).token == inert.token + 8L);
    // Pure-token and open-native values keep storing their word bits.
    ByteArray bits = new ByteArray(16);
    ByteArrayPointerOps.writeAddrArray(bits, 0, Addr.pure(0x1122334455667788L));
    check("positive-pure-bits-stored", bits.readInt64(0) == 0x1122334455667788L);
    // Initialized registered provenance stays exact on pinned carriers.
    try (NativeSegment target = new NativeSegment(16)) {
      target.setLong(4, 0x0A0B0C0D0E0F1011L);
      ByteArray carrier = new ByteArray(16, true);
      NativeSegment srcSeg = (NativeSegment) carrier.mutableContents().owner;
      srcSeg.setLong(0, target.baseAddress() + 4);
      Addr.installPointerCells(srcSeg, Map.of(0L, new Addr.PointerTarget(target, 4)));
      Addr exact = ByteArrayPointerOps.readAddrArray(carrier, 0);
      check("positive-registered-exact",
          exact.profile() == Addr.Profile.NATIVE && exact.owner == target && exact.token == 4
              && !exact.isInertWord());
      check("positive-registered-deref", exact.readInt64OffAt(0) == 0x0A0B0C0D0E0F1011L);
      Addr exactAt = ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 0);
      check("positive-registered-at-exact", exactAt.owner == target && exactAt.token == 4);
      // Storing the inert copy of the same bits into a pure carrier keeps
      // the bytes; reading them back from the pinned carrier still goes
      // through the registration, never through reinterpretation.
      long bitsWord = target.baseAddress() + 4;
      ByteArray pureCopy = new ByteArray(8);
      pureCopy.writeInt64(0, bitsWord);
      Addr inertCopy = ByteArrayPointerOps.readAddrArray(pureCopy, 0);
      ByteArrayPointerOps.writeAddrArray(pureCopy, 0, inertCopy);
      check("positive-inert-bits-rewrite", pureCopy.readInt64(0) == bitsWord);
      // Exact coincidence at an unaligned registered cell likewise keeps
      // its exact native provenance (not inert, not a partial overlap).
      ByteArray uCarrier = new ByteArray(32, true);
      NativeSegment uSrc = (NativeSegment) uCarrier.mutableContents().owner;
      uSrc.setLong(9, bitsWord);
      Addr.installPointerCells(uSrc, Map.of(9L, new Addr.PointerTarget(target, 4)));
      Addr uExact = ByteArrayPointerOps.readWord8ArrayAsAddr(uCarrier, 9);
      check("positive-registered-unaligned-exact",
          uExact.owner == target && uExact.token == 4 && !uExact.isInertWord());
    }
    // Pin migration drops the table with the old owner: the copied-back
    // word loads inertly (never the dropped registration) until the
    // producer registers the new owner.
    try (NativeSegment target2 = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(16, true);
      NativeSegment registered = (NativeSegment) carrier.mutableContents().owner;
      long bits2 = target2.baseAddress() + 4;
      registered.setLong(0, bits2);
      Addr.installPointerCells(registered, Map.of(0L, new Addr.PointerTarget(target2, 4)));
      check("positive-remigrate-before",
          ByteArrayPointerOps.readAddrArray(carrier, 0).owner == target2);
      carrier.unpin();
      carrier.pin();
      Addr after = ByteArrayPointerOps.readAddrArray(carrier, 0);
      check("positive-remigrate-inert",
          after.isInertWord() && after.token == bits2 && !after.eq(target2.addr(4)));
    }
  }

  /** Forgery, stale/closed/overlap, shape, span, and value refusals. */
  private static void negative() {
    // Bits colliding with a live native handle grant no authority.
    try (NativeSegment target = new NativeSegment(16)) {
      long bits = target.baseAddress() + 4;
      ByteArray pure = new ByteArray(16);
      pure.writeInt64(0, bits);
      Addr forged = ByteArrayPointerOps.readAddrArray(pure, 0);
      check("negative-forged-is-inert", forged.isInertWord() && forged.token == bits);
      check("negative-forged-not-target", !forged.eq(target.addr(4)));
      check("negative-forged-not-pure", !forged.eq(Addr.pure(bits)));
      check("negative-forged-lane-not-pure",
          !Addr.eqAddr(forged.owner, forged.token, null, bits));
      expectMsg("negative-forged-read8", IllegalStateException.class, "wrong-profile",
          () -> forged.readInt8Off(0));
      expectMsg("negative-forged-write8", IllegalStateException.class, "wrong-profile",
          () -> forged.writeInt8Off(0, (byte) 1));
      expectMsg("negative-forged-read64at", IllegalStateException.class, "wrong-profile",
          () -> forged.readInt64OffAt(0));
      expectMsg("negative-forged-write64", IllegalStateException.class, "wrong-profile",
          () -> forged.writeInt64Off(0, 1L));
      expectMsg("negative-forged-readAddrOff", IllegalStateException.class, "wrong-profile",
          () -> forged.readAddrOff(0));
      expectMsg("negative-forged-offaddr-lane", IllegalStateException.class, "wrong-profile",
          () -> Addr.readAddrOff(forged.owner, forged.token, 0L));
      expectMsg("negative-forged-offaddr-at", IllegalStateException.class, "wrong-profile",
          () -> Addr.readAddrOffAt(forged.owner, 0L));
      expectMsg("negative-forged-lt", IllegalStateException.class, "inert",
          () -> forged.lt(forged));
      expectMsg("negative-forged-minus", IllegalStateException.class, "inert",
          () -> forged.minus(forged));
      expectMsg("negative-forged-rem", IllegalStateException.class, "inert",
          () -> forged.rem(8L));
      expectMsg("negative-forged-asPure", IllegalStateException.class, "inert",
          () -> forged.asPureToken());
      expect("negative-forged-toInt", IllegalStateException.class, () -> forged.toInt());
      expectMsg("negative-forged-lt-lane", IllegalStateException.class, "inert",
          () -> Addr.ltAddr(forged.owner, forged.token, forged.owner, forged.token));
      expectMsg("negative-forged-minus-lane", IllegalStateException.class, "inert",
          () -> Addr.minusAddr(forged.owner, forged.token, forged.owner, forged.token));
      expectMsg("negative-forged-rem-lane", IllegalStateException.class, "inert",
          () -> Addr.remAddr(forged.owner, forged.token, 8L));
      // Fused plus-bound forms refuse the same way (no laundering via plus).
      expectMsg("negative-forged-lt-plus", IllegalStateException.class, "inert",
          () -> forged.ltPlus(forged, 8L));
      expectMsg("negative-forged-minus-plus", IllegalStateException.class, "inert",
          () -> forged.minusPlus(forged, 8L));
      check("negative-forged-eqplus-not-target", !forged.eqPlus(target.addr(4), 0L));
      // The forged bits were never followed: target bytes unchanged.
      check("negative-forged-target-untouched", target.getLong(4) == 0L);
    }
    // Pinned carriers: unregistered words are inert data (aligned and
    // unaligned), but a registered cell owns its word exactly — stale
    // (zero included), forged-coincident and partial overlaps refuse.
    NativeSegment other = new NativeSegment(16);
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(24, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      long bits = target.baseAddress() + 4;
      src.setLong(0, bits);
      Addr unreg = ByteArrayPointerOps.readAddrArray(carrier, 0);
      check("negative-pinned-unregistered-inert",
          unreg.isInertWord() && unreg.token == bits);
      check("negative-pinned-unregistered-unaligned-inert",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 1).isInertWord());
      check("negative-pinned-forged-not-target", !unreg.eq(target.addr(4)));
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 4)));
      check("negative-pinned-registered-ok", ByteArrayPointerOps.readAddrArray(carrier, 0).token == 4);
      // Coincident bits of a different live handle against this cell stale-refuse.
      src.setLong(0, other.baseAddress());
      expectMsg("negative-pinned-forged-coincident-stale", IllegalStateException.class,
          "stale or unregistered pointer word", () -> ByteArrayPointerOps.readAddrArray(carrier, 0));
      src.setLong(0, bits);
      ByteArrayPointerOps.writeAddrArray(carrier, 0, other.addr(0));
      expectMsg("negative-pinned-stale", IllegalStateException.class,
          "stale or unregistered pointer word", () -> ByteArrayPointerOps.readAddrArray(carrier, 0));
      src.setLong(0, bits);
      check("negative-pinned-restored", ByteArrayPointerOps.readAddrArray(carrier, 0).token == 4);
      // Zero changed word: stale-refuses, never null and never inert.
      ByteArrayPointerOps.writeAddrArray(carrier, 0, Addr.nullAddr());
      expectMsg("negative-pinned-stale-zero-word", IllegalStateException.class,
          "stale or unregistered pointer word", () -> ByteArrayPointerOps.readAddrArray(carrier, 0));
      src.setLong(0, bits);
      check("negative-pinned-restored-after-zero",
          ByteArrayPointerOps.readAddrArray(carrier, 0).token == 4);
      // Unaligned word partially overlapping the registered cell refuses.
      expectMsg("negative-pinned-partial-overlap", IllegalStateException.class,
          "partially overlaps", () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 1));
      Addr closedValue = other.addr(0);
      other.close();
      // Closed value refuses on the pure store without mutating it.
      ByteArray pureDst = new ByteArray(16);
      expectMsg("negative-closed-value-pure", IllegalStateException.class, "closed or missing",
          () -> ByteArrayPointerOps.writeAddrArray(pureDst, 0, closedValue));
      check("negative-closed-value-untouched", pureDst.readInt64(0) == 0L);
    } finally {
      other.close();
    }
    NativeSegment closedTarget = new NativeSegment(8);
    try {
      ByteArray carrier = new ByteArray(16, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      src.setLong(0, closedTarget.baseAddress());
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(closedTarget, 0)));
      closedTarget.close();
      expectMsg("negative-closed-target", IllegalStateException.class, "target closed",
          () -> ByteArrayPointerOps.readAddrArray(carrier, 0));
    } finally {
      closedTarget.close();
    }
    // An aligned word partially overlapping an unaligned registered cell refuses.
    try (NativeSegment target = new NativeSegment(8)) {
      ByteArray carrier = new ByteArray(32, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      src.setLong(17, target.baseAddress());
      Addr.installPointerCells(src, Map.of(17L, new Addr.PointerTarget(target, 0)));
      expectMsg("negative-pinned-partial-overlap-unaligned-cell", IllegalStateException.class,
          "partially overlaps", () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 16));
    }
    // Lifted StablePtr cells own their bytes: exact and unaligned
    // intersections refuse; disjoint words stay inert.
    {
      ByteArray carrier = new ByteArray(32, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr(new Object());
      try {
        src.setLong(0, WORD_7B);
        StablePtrCells.installStablePtrCells(src, Map.of(16L, (Object) ptr));
        expectMsg("negative-pinned-lifted", IllegalStateException.class,
            "lifted StablePtr cell", () -> ByteArrayPointerOps.readAddrArray(carrier, 2));
        expectMsg("negative-pinned-lifted-unaligned", IllegalStateException.class,
            "lifted StablePtr cell", () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 17));
        Addr disjoint = ByteArrayPointerOps.readAddrArray(carrier, 0);
        check("negative-pinned-lifted-disjoint-inert",
            disjoint.isInertWord() && disjoint.token == WORD_7B);
      } finally {
        StableTable.RUNTIME.free(ptr.id);
      }
    }
    // Shape refusals on the pure lane.
    ByteArray mutablePure = new ByteArray(16);
    ByteArray frozenPure = new ByteArray(16).freeze();
    expectMsg("negative-index-on-mutable", IllegalStateException.class, "on mutable",
        () -> ByteArrayPointerOps.indexAddrArray(mutablePure, 0));
    expectMsg("negative-indexAt-on-mutable", IllegalStateException.class, "on mutable",
        () -> ByteArrayPointerOps.indexWord8ArrayAsAddr(mutablePure, 0));
    expectMsg("negative-read-on-frozen", IllegalStateException.class, "frozen",
        () -> ByteArrayPointerOps.readAddrArray(frozenPure, 0));
    // Illegal mutability refuses on pinned carriers too, before any load.
    ByteArray mutablePinned = new ByteArray(16, true);
    ByteArray frozenPinned = new ByteArray(16, true).freeze();
    expectMsg("negative-index-on-pinned-mutable", IllegalStateException.class, "on mutable",
        () -> ByteArrayPointerOps.indexAddrArray(mutablePinned, 0));
    expectMsg("negative-indexAt-on-pinned-mutable", IllegalStateException.class, "on mutable",
        () -> ByteArrayPointerOps.indexWord8ArrayAsAddr(mutablePinned, 0));
    expectMsg("negative-read-on-frozen-pinned", IllegalStateException.class, "frozen",
        () -> ByteArrayPointerOps.readAddrArray(frozenPinned, 0));
    expectMsg("negative-readAt-on-frozen-pinned", IllegalStateException.class, "frozen",
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(frozenPinned, 0));
    expectMsg("negative-write-on-frozen", IllegalStateException.class, "frozen",
        () -> ByteArrayPointerOps.writeAddrArray(frozenPure, 0, Addr.nullAddr()));
    expectMsg("negative-writeAt-on-frozen", IllegalStateException.class, "frozen",
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(frozenPure, 0, Addr.nullAddr()));
    expectMsg("negative-null-carrier", IllegalStateException.class, "null carrier",
        () -> ByteArrayPointerOps.readAddrArray(null, 0));
    expectMsg("negative-null-value", IllegalStateException.class, "null value Addr",
        () -> ByteArrayPointerOps.writeAddrArray(mutablePure, 0, null));
    // Span refusals over the full logical span (pure lane).
    expect("negative-span-elem-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(mutablePure, 2));
    expect("negative-span-byte-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(mutablePure, 9));
    expect("negative-span-partial", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(new ByteArray(12), 1));
    expect("negative-span-pinned-partial", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(new ByteArray(12, true), 1));
    expect("negative-span-pinned-unaligned-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(new ByteArray(16, true), 9));
    expect("negative-span-negative-elem", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(mutablePure, -1));
    expect("negative-span-negative-byte", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(mutablePure, -1));
    expect("negative-byte-offset-narrowing", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(mutablePure, 1L << 32));
    expect("negative-span-overflow", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(mutablePure, Long.MAX_VALUE));
    expect("negative-span-write-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.writeAddrArray(mutablePure, 2, Addr.nullAddr()));
    // Static and managed values refuse without mutating the carrier.
    Addr staticValue = Addr.staticBytes(new byte[] {1, 2, 3});
    expectMsg("negative-static-value-pure", IllegalStateException.class, "static Addr",
        () -> ByteArrayPointerOps.writeAddrArray(mutablePure, 0, staticValue));
    Addr managedValue = Addr.managedAddr(new Object());
    expectMsg("negative-managed-value-pure", IllegalStateException.class, "MANAGED",
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(mutablePure, 0, managedValue));
    check("negative-value-refusals-untouched", mutablePure.readInt64(0) == 0L);
  }

  private static final long BITS_A = 0x1122334455667788L;
  private static final long BITS_B = 0x2233445566778899L;

  private static Addr inertWithBits(long bits) {
    ByteArray src = new ByteArray(8);
    src.writeInt64(0, bits);
    return ByteArrayPointerOps.readAddrArray(src, 0);
  }

  /** Poll until {@code t} is monitor-blocked (or fail if it finished). */
  private static void awaitBlocked(String name, Thread t) throws Exception {
    long deadline = System.nanoTime() + 10_000_000_000L;
    while (System.nanoTime() < deadline) {
      Thread.State state = t.getState();
      if (state == Thread.State.BLOCKED) {
        return;
      }
      if (state == Thread.State.TERMINATED) {
        break;
      }
      Thread.sleep(5);
    }
    throw new AssertionError(name + ": thread not blocked, state=" + t.getState());
  }

  /**
   * Discriminating Pin schedules. The test thread holds
   * {@code arr.pinMonitor()} (reentrantly performing the mutation a
   * racing {@code pin()}/{@code unpin()} would perform under that same
   * monitor) while a loader/storer thread is provably blocked inside
   * the pure operation. Pre-fix, the load read the heap word through
   * the epoch fast path and blocked only when sampling the owner, and
   * the unpinned store wrote through the epoch fast path without the
   * monitor at all, so both operations split across the mutation.
   * Post-fix both block at monitor entry, before touching bytes, so
   * each observes/completes entirely after the mutation.
   */
  private static void pinSchedule() throws Exception {
    // Load: word changes A -> B while the loader is blocked; the load
    // must return B (read after the change), never the pre-change A it
    // could previously read before sampling the owner.
    {
      ByteArray carrier = new ByteArray(8);
      carrier.writeInt64(0, BITS_A);
      Addr[] result = new Addr[1];
      Throwable[] failure = new Throwable[1];
      Thread loader =
          new Thread(
              () -> {
                try {
                  result[0] = ByteArrayPointerOps.readAddrArray(carrier, 0);
                } catch (Throwable t) {
                  failure[0] = t;
                }
              });
      synchronized (carrier.pinMonitor()) {
        loader.start();
        awaitBlocked("regression-pin-schedule-load-atomic", loader);
        carrier.writeInt64(0, BITS_B);
      }
      loader.join(10_000);
      check(
          "regression-pin-schedule-load-atomic",
          !loader.isAlive()
              && failure[0] == null
              && result[0] != null
              && result[0].isInertWord()
              && result[0].token == BITS_B);
    }
    // Store: word changes to A while the storer is blocked; released
    // afterwards, the store must land last (B), never be overwritten by
    // the mutation it raced (the pre-fix lost-update shape).
    {
      ByteArray carrier = new ByteArray(8);
      Addr inertB = inertWithBits(BITS_B);
      Throwable[] failure = new Throwable[1];
      Thread storer =
          new Thread(
              () -> {
                try {
                  ByteArrayPointerOps.writeAddrArray(carrier, 0, inertB);
                } catch (Throwable t) {
                  failure[0] = t;
                }
              });
      synchronized (carrier.pinMonitor()) {
        storer.start();
        awaitBlocked("regression-pin-schedule-store-atomic", storer);
        carrier.writeInt64(0, BITS_A);
      }
      storer.join(10_000);
      check(
          "regression-pin-schedule-store-atomic",
          !storer.isAlive() && failure[0] == null && carrier.readInt64(0) == BITS_B);
    }
  }

  /**
   * Inert stores onto registered slots, shrunk pinned spans, lifted
   * store overlaps, and the {@code allowUserFfi} raw-store bypass.
   */
  private static void collision() {
    Addr inert7b = inertWithBits(WORD_7B);
    // Registered exact/partial collisions refuse; disjoint inert lands.
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(32, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      long bits = target.baseAddress() + 4;
      src.setLong(0, bits);
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 4)));
      Addr inertCoincident = inertWithBits(bits);
      expectMsg(
          "negative-inert-coincident-overwrite-registered",
          IllegalStateException.class,
          "registered pointer cell",
          () -> ByteArrayPointerOps.writeAddrArray(carrier, 0, inertCoincident));
      check(
          "negative-inert-coincident-word-unchanged",
          carrier.readInt64(0) == bits
              && ByteArrayPointerOps.readAddrArray(carrier, 0).owner == target);
      expectMsg(
          "negative-inert-byte-coincident-overwrite",
          IllegalStateException.class,
          "registered pointer cell",
          () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 0, inertCoincident));
      expectMsg(
          "negative-inert-partial-overwrite-registered",
          IllegalStateException.class,
          "registered pointer cell",
          () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 1, inertCoincident));
      check(
          "negative-inert-collision-word-unchanged",
          carrier.readInt64(0) == bits && carrier.readInt64(8) == 0L);
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 8, inert7b);
      Addr disjoint = ByteArrayPointerOps.readAddrArray(carrier, 1);
      check(
          "positive-inert-disjoint-pinned-store",
          carrier.readInt64(8) == WORD_7B && disjoint.isInertWord() && disjoint.token == WORD_7B);
      // The raw profile flag must not bypass the collision refusal for
      // inert values; a disjoint inert store still lands logically.
      try {
        System.setProperty("ghcjvm.allowUserFfi", "true");
        expectMsg(
            "negative-raw-inert-coincident-refused",
            IllegalStateException.class,
            "registered pointer cell",
            () -> ByteArrayPointerOps.writeAddrArray(carrier, 0, inertCoincident));
        ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 16, inert7b);
        check("positive-raw-inert-disjoint-store", carrier.readInt64(16) == WORD_7B);
      } finally {
        System.clearProperty("ghcjvm.allowUserFfi");
      }
      check(
          "negative-raw-inert-word-unchanged",
          ByteArrayPointerOps.readAddrArray(carrier, 0).owner == target);
    }
    // Partial overlap with an unaligned registered cell refuses; an
    // exactly adjacent inert word is disjoint and lands.
    try (NativeSegment target = new NativeSegment(8)) {
      ByteArray carrier = new ByteArray(32, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      src.setLong(9, target.baseAddress());
      Addr.installPointerCells(src, Map.of(9L, new Addr.PointerTarget(target, 0)));
      expectMsg(
          "negative-inert-partial-overwrite-unaligned-cell",
          IllegalStateException.class,
          "registered pointer cell",
          () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 16, inert7b));
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 17, inert7b);
      check(
          "positive-inert-adjacent-unaligned-store",
          carrier.readInt64(17) == WORD_7B && carrier.readInt64(9) == target.baseAddress());
    }
    // Pinned stores check the actual logical span after shrink, not
    // the larger physical contents allocation.
    {
      ByteArray shrinking = new ByteArray(32, true);
      shrinking.mutableContents();
      shrinking.shrink(16);
      expect(
          "negative-pinned-store-after-shrink-span",
          IndexOutOfBoundsException.class,
          () -> ByteArrayPointerOps.writeAddrArray(shrinking, 2, inert7b));
      expect(
          "negative-pinned-null-store-after-shrink",
          IndexOutOfBoundsException.class,
          () -> ByteArrayPointerOps.writeAddrArray(shrinking, 2, Addr.nullAddr()));
      expect(
          "negative-pinned-byte-store-after-shrink",
          IndexOutOfBoundsException.class,
          () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(shrinking, 16, inert7b));
      ByteArrayPointerOps.writeAddrArray(shrinking, 1, inert7b);
      check(
          "positive-pinned-store-inside-shrunk",
          shrinking.readInt64(8) == WORD_7B && shrinking.length() == 16);
    }
    // Lifted intersections refuse on the pinned pure store lane too,
    // for inert and non-inert values alike, leaving bytes untouched.
    {
      ByteArray carrier = new ByteArray(32, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(src, Map.of(16L, (Object) ptr));
        expectMsg(
            "negative-pinned-store-lifted-overlap",
            IllegalStateException.class,
            "lifted",
            () -> ByteArrayPointerOps.writeAddrArray(carrier, 2, inert7b));
        expectMsg(
            "negative-pinned-store-lifted-noninert",
            IllegalStateException.class,
            "lifted",
            () -> ByteArrayPointerOps.writeAddrArray(carrier, 2, Addr.pure(0x1234L)));
        check("negative-pinned-store-lifted-untouched", carrier.readInt64(16) == 0L);
      } finally {
        StableTable.RUNTIME.free(ptr.id);
      }
    }
  }

  private static void run() throws Exception {
    regression();
    pinSchedule();
    positive();
    negative();
    collision();
    System.out.println("addrword253-checks " + checks);
  }

  public static void main(String[] args) throws Exception {
    run();
  }
}
