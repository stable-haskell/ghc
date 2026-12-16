// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Goal 0037 addr302: {@code minusAddr#} against the pure null token.
 *
 * <p>Regression: T2917a ({@code alloca} pointer {@code minusPtr} {@code
 * nullPtr}) refused {@code NATIVE vs PURE}. T4442 ({@code
 * castStablePtrToPtr sp `minusPtr` nullPtr}) must yield the live stable
 * id with no {@code ClassCastException} and no StablePtr-to-Addr
 * conversion. Positive: object, fused-after-plus, and two-lane signed
 * words, both orders, with {@code allowUserFfi} on and off, plus a live
 * D-136 borrow. Negative: nonzero pure tokens, inert words, forged and
 * released stable pointers, Java null, managed, static, and closed
 * owners fail closed.
 */
public final class NullMinus302Check {
  private NullMinus302Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) {
      failures++;
    }
  }

  private static void expectRefused(String name, Runnable action) {
    try {
      action.run();
    } catch (ClassCastException e) {
      check(name, false);
      return;
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().contains("REFUSED"));
      return;
    } catch (RuntimeException e) {
      check(name, false);
      return;
    }
    check(name, false);
  }

  public static void main(String[] args) {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    try {
      run(false);
      run(true);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
    System.out.println("nullminus302-checks " + checks);
    if (failures != 0) {
      throw new AssertionError(failures + " null-minus checks failed");
    }
  }

  private static void run(boolean ffi) {
    System.setProperty("ghcjvm.allowUserFfi", Boolean.toString(ffi));
    NativeSegment seg = new NativeSegment(32);
    NativeSegment other = new NativeSegment(16);
    NativeSegment closed = new NativeSegment(16);
    try {
      Addr p = seg.addr(8);
      Addr base = seg.addr(0);
      long word = seg.baseAddress() + p.token;
      long abs8 = seg.baseAddress() + p.token + 8L;
      check("regression-t2917a-object",
          word != p.token && p.minus(Addr.nullAddr()) == word);
      check("regression-t2917a-object-rev", Addr.nullAddr().minus(p) == 0L - word);
      check("regression-t2917a-fused-plus", p.minusPlus(Addr.nullAddr(), 8L) == abs8);
      check("regression-t2917a-fused-by", Addr.nullAddr().minusByPlus(p, 8L) == 0L - abs8);
      check("regression-t2917a-fused-carrier",
          Addr.minusPlusCarrier(p, 8L, Addr.nullAddr()) == abs8
              && Addr.minusByPlusCarrier(Addr.nullAddr(), p, 8L) == 0L - abs8);
      long lane = Addr.plusAddr(p.owner, p.token, 8L);
      long laneWord = seg.baseAddress() + lane;
      check("regression-t2917a-lane",
          Addr.minusAddr(p.owner, p.token, null, 0L) == word
              && Addr.minusAddr(null, 0L, p.owner, lane) == 0L - laneWord);
      check("positive-same-owner", seg.addr(24).minus(seg.addr(8)) == 16L);
      check("positive-pure-null",
          Addr.pure(20L).minus(Addr.pure(5L)) == 15L
              && Addr.nullAddr().minus(Addr.nullAddr()) == 0L
              && Addr.minusAddr(null, 0L, null, 0L) == 0L);
      check("positive-ffi-native-null", base.minus(Addr.nullAddr()) == seg.baseAddress());

      long bits = 0x8000000000000010L;
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment hiSeg =
          java.lang.foreign.MemorySegment.ofAddress(bits).reinterpret(16);
      Addr hi = NativeSegment.borrowExternal(hiSeg).addr(0);
      long hw = hi.wordBits();
      check("positive-signed-high",
          hw == bits && hw < 0L
              && hi.minus(Addr.nullAddr()) == hw
              && Addr.nullAddr().minus(hi) == 0L - hw
              && Addr.minusAddr(hi.owner, 0L, null, 0L) == hw);

      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment interiorSeg =
          java.lang.foreign.MemorySegment.ofAddress(seg.baseAddress() + 8).reinterpret(16);
      Addr interior = NativeSegment.borrowExternal(interiorSeg).addr(0);
      if (ffi) {
        check("positive-d136-borrow",
            interior.minus(base) == 8L && base.minus(interior) == -8L);
      } else {
        expectRefused("negative-ffi-off-borrow", () -> interior.minus(base));
      }
      check("positive-external-minus-null",
          interior.minus(Addr.nullAddr()) == interior.wordBits());
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment e1Seg =
          java.lang.foreign.MemorySegment.ofAddress(0x100000L).reinterpret(16);
      Addr e1 = NativeSegment.borrowExternal(e1Seg).addr(0);
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment e2Seg =
          java.lang.foreign.MemorySegment.ofAddress(0x200000L).reinterpret(16);
      Addr e2 = NativeSegment.borrowExternal(e2Seg).addr(0);
      expectRefused("negative-unrelated-external", () -> e1.minus(e2));

      expectRefused("negative-nonzero", () -> p.minus(Addr.pure(1L)));
      expectRefused("negative-nonzero-rev", () -> Addr.pure(1L).minus(p));
      expectRefused("negative-nonzero-lane", () -> Addr.minusAddr(p.owner, p.token, null, 1L));
      expectRefused("negative-fused-nonzero", () -> p.minusByPlus(Addr.nullAddr(), 1L));
      expectRefused("negative-fused-nonzero-rev", () -> Addr.nullAddr().minusPlus(p, 1L));
      expectRefused("negative-unrelated-native", () -> p.minus(other.addr(0)));

      Addr inert0 = Addr.box(Addr.InertWords.INSTANCE, 0L);
      Addr inertN = Addr.inertWord(0x1111L);
      expectRefused("negative-inert-zero", () -> inert0.minus(Addr.nullAddr()));
      expectRefused("negative-inert-zero-rev", () -> Addr.nullAddr().minus(inert0));
      expectRefused("negative-inert-lane", () -> Addr.minusAddr(inert0.owner, 0L, null, 0L));
      expectRefused("negative-inert-fused", () -> inert0.minusPlus(Addr.nullAddr(), 0L));
      expectRefused("negative-inert-bits", () -> p.minus(inertN));

      Addr st = Addr.staticBytes(new byte[] {1, 2, 3});
      expectRefused("negative-static", () -> st.minus(Addr.nullAddr()));
      expectRefused("negative-static-rev", () -> Addr.nullAddr().minus(st));
      expectRefused("negative-static-lane", () -> Addr.minusAddr(st.owner, 0L, null, 0L));

      Addr managed = Addr.managedAddr("anchor");
      expectRefused("negative-managed", () -> managed.minus(Addr.nullAddr()));
      expectRefused("negative-managed-rev", () -> Addr.nullAddr().minus(managed));
      expectRefused("negative-managed-lane",
          () -> Addr.minusAddr(managed.owner, managed.token, null, 0L));
      check("positive-managed-same", managed.plus(4L).minus(managed) == 4L);

      expectRefused("negative-js-null", () -> Addr.minusCarrier(null, Addr.nullAddr()));
      expectRefused("negative-js-null-right", () -> Addr.minusCarrier(Addr.nullAddr(), null));
      expectRefused("negative-js-null-minus", () -> p.minus(null));

      Addr closedAddr = closed.addr(0);
      closed.close();
      expectRefused("negative-closed", () -> closedAddr.minus(Addr.nullAddr()));
      expectRefused("negative-closed-rev", () -> Addr.nullAddr().minus(closedAddr));
      expectRefused("negative-closed-fused", () -> closedAddr.minusPlus(Addr.nullAddr(), 0L));
      expectRefused("negative-closed-lane",
          () -> Addr.minusAddr(closedAddr.owner, closedAddr.token, null, 0L));

      stable(ffi);
    } finally {
      seg.close();
      other.close();
      closed.close();
    }
  }

  private static void stable(boolean ffi) {
    final StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr(new Object());
    final StableTable.StablePtr sp2 = StableTable.RUNTIME.mkPtr(new Object());
    boolean freed = false;
    try {
      long id = sp.id;
      check("positive-stable-not-addr", !Addr.class.isInstance(sp));
      check("regression-t4442-stable-minus-null", Addr.minusCarrier(sp, Addr.nullAddr()) == id);
      check("regression-t4442-null-minus-stable",
          Addr.minusCarrier(Addr.nullAddr(), sp) == 0L - id);
      check("regression-t4442-lane",
          Addr.minusAddr(sp, 0L, null, 0L) == id
              && Addr.minusAddr(null, 0L, sp, 0L) == 0L - id);
      check("regression-t4442-fused-carrier",
          Addr.minusByPlusCarrier(sp, Addr.nullAddr(), 0L) == id
              && Addr.minusPlusCarrier(Addr.nullAddr(), 0L, sp) == 0L - id);
      if (ffi) {
        check("positive-ffi-stable-fused-delta",
            Addr.minusByPlusCarrier(sp, Addr.nullAddr(), 3L) == id - 3L);
      } else {
        expectRefused("negative-stable-fused-delta",
            () -> Addr.minusByPlusCarrier(sp, Addr.nullAddr(), 3L));
      }
      expectRefused("negative-stable-plus-carrier",
          () -> Addr.minusPlusCarrier(sp, 0L, Addr.nullAddr()));
      expectRefused("negative-stable-lane-offset", () -> Addr.minusAddr(sp, 4L, null, 0L));
      StableTable.StablePtr bogus = new StableTable.StablePtr(99L, new Object(), null);
      StableTable.StablePtr twin = new StableTable.StablePtr(id, new Object(), null);
      expectRefused("negative-bogus", () -> Addr.minusCarrier(bogus, Addr.nullAddr()));
      expectRefused("negative-bogus-rev", () -> Addr.minusCarrier(Addr.nullAddr(), bogus));
      expectRefused("negative-bogus-lane", () -> Addr.minusAddr(bogus, 0L, null, 0L));
      expectRefused("negative-bogus-coincident", () -> Addr.minusCarrier(twin, Addr.nullAddr()));
      if (ffi) {
        check("positive-ffi-stable-word",
            Addr.minusCarrier(sp, Addr.pure(3L)) == id - 3L);
        check("positive-ffi-stable-pair",
            Addr.minusCarrier(sp, sp2) == id - sp2.id);
      } else {
        expectRefused("negative-noffi-stable-word", () -> Addr.minusCarrier(sp, Addr.pure(3L)));
        expectRefused("negative-noffi-stable-pair", () -> Addr.minusCarrier(sp, sp2));
      }
      StableTable.RUNTIME.free(sp.id);
      freed = true;
      StableTable.StablePtr released = sp;
      expectRefused("negative-released", () -> Addr.minusCarrier(released, Addr.nullAddr()));
      expectRefused("negative-released-rev",
          () -> Addr.minusCarrier(Addr.nullAddr(), released));
      expectRefused("negative-released-lane",
          () -> Addr.minusAddr(released, 0L, null, 0L));
      expectRefused("negative-released-ffi-word",
          () -> Addr.minusCarrier(released, Addr.pure(3L)));
    } finally {
      if (!freed) {
        StableTable.RUNTIME.free(sp.id);
      }
      StableTable.RUNTIME.free(sp2.id);
    }
  }
}
