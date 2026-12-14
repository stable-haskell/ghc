// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Goal 0037 stable253 inert StablePtr# word triad for the ByteArray#
 * StablePtr ops only (element + Word8As at arbitrary offsets).
 *
 * <p>Regression: upstream {@code codeGen/should_run/CheckBoundsOK.hs}
 * fills arrays with repeated {@code 0x7b} and moves StablePtr# words
 * mutable-unpinned -&gt; pinned and frozen -&gt; mutable-unpinned; before
 * this slice every such load refused as unregistered/unpinned.
 * Positive (+): all 64 bits (including zero and arbitrary patterns)
 * survive element/Word8As roundtrips across pinned, unpinned and
 * frozen carriers; a live-id bit pattern stays inert (never the live
 * carrier, never dereferenced/freed, no root); genuine ByteArray writes
 * expose exactly the little-endian ptr.id token while registered cells
 * still return the identical carrier. Adversarial (-): frozen writes,
 * wrong-kind carriers, logical-span/overflow refusals, partial
 * overlap, stale-after-free, null/impostor values, and the strict
 * OffAddr# lane refusing inert words all fail closed.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.StableWord253Check}.
 */
public final class StableWord253Check {
  private StableWord253Check() {}


  private static int checks;
  private static final long PATTERN_7B = 0x7b7b7b7b7b7b7b7bL;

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
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got "
              + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static void expectStale(
      String name, String op, long id, long at, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      String msg = failure.getMessage();
      if (failure instanceof IllegalStateException
          && msg != null
          && msg.contains(op)
          && msg.contains("stale StablePtr")
          && msg.contains(String.valueOf(id))
          && msg.contains(String.valueOf(at))) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected stale refusal with context, got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected stale refusal with context");
  }

  /** Exactly the 8 little-endian bytes of {@code id} at {@code at}. */
  private static boolean tokenLe(ByteArray ba, long at, long id) {
    for (int i = 0; i < 8; i++) {
      if (ba.readInt8((int) (at + i)) != (byte) (id >>> (8 * i))) {
        return false;
      }
    }
    return true;
  }

  /** Every byte outside {@code [lo, hi)} equals {@code want}. */
  private static boolean bytesOutside(ByteArray ba, long lo, long hi, byte want) {
    for (int i = 0; i < ba.length(); i++) {
      if ((i < lo || i >= hi) && ba.readInt8(i) != want) {
        return false;
      }
    }
    return true;
  }

  private static ByteArray filled(int size, byte value, boolean pinned) {
    ByteArray ba = new ByteArray(size, pinned);
    ba.setRange(0, size, value);
    return ba;
  }

  /** Exact CheckBoundsOK regression: 0x7b mutable-unpinned -> pinned, frozen -> mutable-unpinned. */
  private static void regressionCheckBoundsOK() {
    ByteArray arrU = filled(32, (byte) 0x7b, false);
    ByteArray arrP = filled(32, (byte) 0x7b, true);
    Object word = StablePtrCells.readStablePtrArray(arrU, 1);
    StablePtrCells.writeStablePtrArray(arrP, 1, word);
    check("regression-7b-mutable-unpinned-to-pinned", arrP.readInt64(8) == PATTERN_7B);

    ByteArray frozen = filled(32, (byte) 0x7b, false).freeze();
    ByteArray arrU2 = new ByteArray(32);
    Object frozenWord = StablePtrCells.indexStablePtrArray(frozen, 2);
    StablePtrCells.writeStablePtrArray(arrU2, 2, frozenWord);
    check("regression-7b-frozen-to-mutable-unpinned", arrU2.readInt64(16) == PATTERN_7B);

    Object atWord = StablePtrCells.readWord8ArrayAsStablePtr(arrU, 3);
    StablePtrCells.writeWord8ArrayAsStablePtr(arrP, 5, atWord);
    check("regression-7b-word8as-unaligned-to-pinned", arrP.readInt64(5) == PATTERN_7B);

    Object frozenAt = StablePtrCells.indexWord8ArrayAsStablePtr(frozen, 7);
    StablePtrCells.writeWord8ArrayAsStablePtr(arrU2, 7, frozenAt);
    check("regression-7b-word8as-frozen-to-unpinned", arrU2.readInt64(7) == PATTERN_7B);
  }

  /** Positive: zero/arbitrary bits, live-id collision inert, registered identity. */
  private static void positiveInertRoundtrips() {
    long bits = 0x0123456789abcdefL;
    ByteArray src = new ByteArray(32);
    src.writeInt64(0, 0L);
    src.writeInt64(8, bits);
    ByteArray pinned = new ByteArray(32, true);

    Object zero = StablePtrCells.readStablePtrArray(src, 0);
    StablePtrCells.writeStablePtrArray(pinned, 0, zero);
    check("positive-zero-bits-preserved", pinned.readInt64(0) == 0L);

    Object value = StablePtrCells.readStablePtrArray(src, 1);
    StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 9, value);
    check("positive-arbitrary-bits-unaligned", pinned.readInt64(9) == bits);

    // Ownerless pinned-at-birth (no contents taken), unaligned offset.
    ByteArray ownerlessPinned = new ByteArray(32, true);
    ownerlessPinned.writeInt64(3, bits);
    Object ownerlessWord = StablePtrCells.readWord8ArrayAsStablePtr(ownerlessPinned, 3);
    ByteArray ownerlessDst = new ByteArray(32);
    StablePtrCells.writeWord8ArrayAsStablePtr(ownerlessDst, 3, ownerlessWord);
    check("positive-ownerless-unaligned", ownerlessDst.readInt64(3) == bits);

    Object back = StablePtrCells.readWord8ArrayAsStablePtr(pinned, 9);
    ByteArray dst = new ByteArray(32);
    StablePtrCells.writeStablePtrArray(dst, 1, back);
    check("positive-roundtrip-to-unpinned", dst.readInt64(8) == bits);

    // Owner-backed (contents taken) inert store stores the same bits.
    NativeSegment owner = (NativeSegment) pinned.mutableContents().owner;
    Object again = StablePtrCells.readStablePtrArray(dst, 1);
    StablePtrCells.writeStablePtrArray(pinned, 2, again);
    check("positive-owner-backed-bits", pinned.readInt64(16) == bits && owner.getLong(16) == bits);

    // Live-id collision: bits naming a live carrier stay inert.
    Object payload = new Object();
    StableTable.StablePtr live = StableTable.RUNTIME.mkPtr(payload);
    try {
      ByteArray collisionSrc = new ByteArray(16);
      collisionSrc.writeInt64(0, live.id);
      Object inert = StablePtrCells.readStablePtrArray(collisionSrc, 0);
      check("positive-live-id-collision-not-carrier", inert != live);
      expectMsg("positive-live-id-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(inert));
      expectMsg("positive-live-id-free-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.free(inert));
      expectMsg("positive-live-id-equal-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.equal(inert, live));
      check("positive-live-id-carrier-unaffected",
          StableTable.RUNTIME.contains(live) && StablePtrOps.deRef(live) == payload);
      ByteArray collisionDst = new ByteArray(16, true);
      StablePtrCells.writeStablePtrArray(collisionDst, 0, inert);
      check("positive-live-id-bits-preserved", collisionDst.readInt64(0) == live.id);
      check("positive-live-id-still-live",
          StableTable.RUNTIME.contains(live) && StablePtrOps.deRef(live) == payload);
    } finally {
      StableTable.RUNTIME.free(live.id);
    }

    // Registered identity unchanged on owner-backed arrays.
    StableTable.StablePtr registered = StableTable.RUNTIME.mkPtr("payload");
    try {
      StablePtrCells.writeStablePtrArray(pinned, 3, registered);
      Object loaded = StablePtrCells.readStablePtrArray(pinned, 3);
      // Genuine write: exact ptr.id token at 24..31, neighbors unchanged
      // (zero below the inert bits writes, bits at 9..23 as stored above).
      boolean neighbors = true;
      for (int i = 0; i < 24; i++) {
        byte want = i < 9 ? (byte) 0
            : (byte) (bits >>> (8 * (i < 16 ? i - 9 : i - 16)));
        neighbors &= pinned.readInt8(i) == want;
      }
      check("positive-registered-identical", loaded == registered
          && tokenLe(pinned, 24, registered.id) && neighbors);
      check("positive-registered-eq", StablePtrOps.equal(loaded, registered) == 1L);
      check("positive-registered-deref", StablePtrOps.deRef(loaded).equals("payload"));

      ByteArray frozenBase = new ByteArray(32, true);
      NativeSegment frozenOwner = (NativeSegment) frozenBase.mutableContents().owner;
      StablePtrCells.installStablePtrCells(frozenOwner, Map.of(0L, (Object) registered));
      check("positive-frozen-registered-identical",
          StablePtrCells.indexStablePtrArray(frozenBase.freeze(), 0) == registered);
    } finally {
      StableTable.RUNTIME.free(registered.id);
    }
  }

  /** Adversarial: kind/span/overflow/overlap/stale/null refusals and strict OffAddr. */
  private static void adversarialRefusals() {
    ByteArray mut = filled(32, (byte) 0x7b, false);
    Object inert = StablePtrCells.readStablePtrArray(mut, 0);
    ByteArray frozen = filled(32, (byte) 0x11, false).freeze();

    expectMsg("adversarial-frozen-write-refused", IllegalStateException.class, "frozen",
        () -> StablePtrCells.writeStablePtrArray(frozen, 0, inert));
    expectMsg("adversarial-frozen-word8as-write-refused", IllegalStateException.class, "frozen",
        () -> StablePtrCells.writeWord8ArrayAsStablePtr(frozen, 0, inert));
    check("adversarial-frozen-bytes-unchanged", frozen.readInt64(0) == 0x1111111111111111L);
    expectMsg("adversarial-mutable-index-refused", IllegalStateException.class, "on mutable",
        () -> StablePtrCells.indexStablePtrArray(mut, 0));
    expectMsg("adversarial-frozen-read-refused", IllegalStateException.class, "frozen",
        () -> StablePtrCells.readStablePtrArray(frozen, 0));
    expectMsg("adversarial-span-read-refused", IndexOutOfBoundsException.class, "span",
        () -> StablePtrCells.readStablePtrArray(mut, 4));
    expectMsg("adversarial-span-index-refused", IndexOutOfBoundsException.class, "span",
        () -> StablePtrCells.indexStablePtrArray(frozen, 4));
    expectMsg("adversarial-span-write-refused", IndexOutOfBoundsException.class, "span",
        () -> StablePtrCells.writeStablePtrArray(mut, 4, inert));
    expectMsg("adversarial-span-word8as-refused", IndexOutOfBoundsException.class, "span",
        () -> StablePtrCells.readWord8ArrayAsStablePtr(mut, 25));
    expectMsg("adversarial-negative-word8as-refused", IndexOutOfBoundsException.class, "span",
        () -> StablePtrCells.readWord8ArrayAsStablePtr(mut, -1));
    expectMsg("adversarial-negative-index-refused", IndexOutOfBoundsException.class, "span",
        () -> StablePtrCells.readStablePtrArray(mut, -1));
    expectMsg("adversarial-overflow-index-refused", IndexOutOfBoundsException.class, "overflow",
        () -> StablePtrCells.readStablePtrArray(mut, Long.MAX_VALUE));
    expectMsg("adversarial-null-value-refused", IllegalStateException.class, "null carrier",
        () -> StablePtrCells.writeStablePtrArray(mut, 0, null));
    expectMsg("adversarial-null-carrier-refused", IllegalStateException.class, "null carrier",
        () -> StablePtrCells.readStablePtrArray(null, 0));
    expectMsg("adversarial-impostor-refused", IllegalStateException.class, "non-StablePtr carrier",
        () -> StablePtrCells.writeStablePtrArray(mut, 0, "not-a-carrier"));

    ByteArray pinned = new ByteArray(32, true);
    pinned.mutableContents();
    StableTable.StablePtr registered = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr stale = StableTable.RUNTIME.mkPtr(new Object());
    try {
      StablePtrCells.writeStablePtrArray(pinned, 1, registered);
      check("adversarial-registered-setup", StablePtrCells.readStablePtrArray(pinned, 1) == registered);
      expectMsg("adversarial-partial-overlap-write-refused", IllegalStateException.class,
          "partially overlaps",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 9, inert));
      expectMsg("adversarial-partial-overlap-load-refused", IllegalStateException.class,
          "unregistered lifted cell",
          () -> StablePtrCells.readWord8ArrayAsStablePtr(pinned, 9));

      StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 8, inert);
      Object replaced = StablePtrCells.readStablePtrArray(pinned, 1);
      check("adversarial-exact-replacement-is-inert",
          replaced != registered && pinned.readInt64(8) == PATTERN_7B);

      StablePtrCells.writeStablePtrArray(pinned, 2, stale);
      StableTable.RUNTIME.free(stale.id);
      expectStale("adversarial-stale-refused", "readStablePtrArray#", stale.id, 16,
          () -> StablePtrCells.readStablePtrArray(pinned, 2));
    } finally {
      StableTable.RUNTIME.free(registered.id);
    }

    // OffAddr lane stays strict: no inert words there.
    try (NativeSegment seg = new NativeSegment(32)) {
      seg.setLong(0, PATTERN_7B);
      Addr base = seg.addr(0);
      expectMsg("adversarial-offaddr-load-refused", IllegalStateException.class,
          "unregistered lifted cell",
          () -> StablePtrCells.indexStablePtrOffAddr(base, 0));
      expectMsg("adversarial-offaddr-write-refused", IllegalStateException.class,
          "non-StablePtr carrier",
          () -> StablePtrCells.writeStablePtrOffAddr(base, 0, inert));
      expectMsg("adversarial-offaddr-word8as-write-refused", IllegalStateException.class,
          "non-StablePtr carrier",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 0, inert));
    }
  }

  /** Bounded yield-poll (no sleeps) until a thread blocks on a monitor. */
  private static void awaitBlocked(String name, Thread thread) {
    for (int i = 0; i < 2_000_000; i++) {
      Thread.State state = thread.getState();
      if (state == Thread.State.BLOCKED) {
        check(name, true);
        return;
      }
      if (state == Thread.State.TERMINATED) {
        break;
      }
      Thread.yield();
    }
    throw new AssertionError(name + ": thread never blocked, state=" + thread.getState());
  }

  /**
   * Regression (cellrace254): while the owner monitor is held by main, a
   * store thread blocks after the Pin monitor is taken, so a racing unpin
   * cannot detach storage mid-store. Pre-fix the unpin completed on the
   * free Pin monitor and the inert store landed on the detached owner.
   * Main takes {@code synchronized(owner)} BEFORE {@code store.start()}:
   * both store lanes take Pin then owner, so the store deterministically
   * blocks on owner while holding Pin (starting the thread first raced
   * main's monitor entry and let the store complete -- TERMINATED).
   */
  private static void racingInertStoreVsUnpin() throws Exception {
    long bits = 0x5a5a5a5a5a5a5a5aL;
    ByteArray srcObj = new ByteArray(8);
    srcObj.writeInt64(0, bits);
    Object inert = StablePtrCells.readStablePtrArray(srcObj, 0);
    ByteArray ba = new ByteArray(32, true);
    NativeSegment owner = (NativeSegment) ba.mutableContents().owner;
    boolean[] done = {false, false};
    Throwable[] failure = new Throwable[2];
    Thread store = new Thread(() -> {
      try {
        StablePtrCells.writeStablePtrArray(ba, 0, inert);
      } catch (Throwable e) {
        failure[0] = e;
      } finally {
        done[0] = true;
      }
    });
    Thread unpin = new Thread(() -> {
      try {
        ba.unpin();
      } catch (Throwable e) {
        failure[1] = e;
      } finally {
        done[1] = true;
      }
    });
    synchronized (owner) {
      store.start();
      awaitBlocked("racing-inert-store-blocked-on-owner", store);
      unpin.start();
      awaitBlocked("racing-unpin-blocked-on-pin", unpin);
      check("racing-neither-completed-while-coordinated", !done[0] && !done[1]);
    }
    store.join(10_000);
    unpin.join(10_000);
    check("racing-inert-threads-finished", !store.isAlive() && !unpin.isAlive());
    if (failure[0] != null || failure[1] != null) {
      throw new AssertionError("racing-inert thread failure", failure[0] != null ? failure[0] : failure[1]);
    }
    check("racing-inert-store-not-lost", ba.readInt64(0) == bits);
    check("racing-inert-owner-bits", owner.getLong(0) == bits);
  }

  /**
   * Genuine carrier racing unpin: isolation, then identity and stale
   * refusal. Same ordering as the inert lane: main holds {@code
   * synchronized(owner)} before {@code store.start()}, so the genuine
   * store (Pin -&gt; owner via {@code storeCell}) deterministically
   * blocks on owner while holding Pin instead of racing main's entry.
   */
  private static void racingGenuineStoreVsUnpin() throws Exception {
    ByteArray ba = new ByteArray(32, true);
    NativeSegment owner = (NativeSegment) ba.mutableContents().owner;
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr("racing-payload");
    boolean[] carrierFreed = {false};
    boolean[] done = {false, false};
    Throwable[] failure = new Throwable[2];
    try {
      Thread store = new Thread(() -> {
        try {
          StablePtrCells.writeStablePtrArray(ba, 1, carrier);
        } catch (Throwable e) {
          failure[0] = e;
        } finally {
          done[0] = true;
        }
      });
      Thread unpin = new Thread(() -> {
        try {
          ba.unpin();
        } catch (Throwable e) {
          failure[1] = e;
        } finally {
          done[1] = true;
        }
      });
      synchronized (owner) {
        store.start();
        awaitBlocked("racing-genuine-store-blocked-on-owner", store);
        unpin.start();
        awaitBlocked("racing-genuine-unpin-blocked-on-pin", unpin);
        check("racing-genuine-neither-completed", !done[0] && !done[1]);
      }
      store.join(10_000);
      unpin.join(10_000);
      check("racing-genuine-threads-finished", !store.isAlive() && !unpin.isAlive());
      if (failure[0] != null || failure[1] != null) {
        throw new AssertionError("racing-genuine thread failure",
            failure[0] != null ? failure[0] : failure[1]);
      }
      StablePtrCells.writeStablePtrArray(ba, 1, carrier);
      check("racing-genuine-after-repin-identical",
          StablePtrCells.readStablePtrArray(ba, 1) == carrier
              && tokenLe(ba, 8, carrier.id)
              && bytesOutside(ba, 8, 16, (byte) 0));
      StableTable.RUNTIME.free(carrier.id);
      carrierFreed[0] = true;
      expectStale("racing-genuine-stale-after-free", "readStablePtrArray#", carrier.id, 8,
          () -> StablePtrCells.readStablePtrArray(ba, 1));
    } finally {
      if (!carrierFreed[0]) {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    regressionCheckBoundsOK();
    positiveInertRoundtrips();
    adversarialRefusals();
    racingInertStoreVsUnpin();
    racingGenuineStoreVsUnpin();
    System.out.println("StableWord253Check PASS " + checks);
  }
}
