// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Focused {@code unpackClosure#} checks for the live/dead WEAK seam
 * ({@code heap_weak}): a live weak decodes as WEAK with its intact
 * triple; a claimed-dead weak decodes as the frozen six-word DEAD_WEAK
 * CONSTR ({@code heap_weak} expects {@code ConstrClosure} after GC)
 * with no references, one canonical native struct whose
 * tables-next-to-code neighbours carry the exact ASCII
 * NUL-terminated {@code DEAD_WEAK} descriptor {@code dataConNames}
 * reads, and no retained key/value/action. The race leg pins that a
 * concurrent death never publishes a torn mix.
 */
public final class UnpackDeadWeakCheck {
  private static int passed;

  private UnpackDeadWeakCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("UnpackDeadWeakCheck: " + name);
    }
    passed++;
  }

  private static Fiber fiber() {
    return new Fiber(100000, 1000, false);
  }

  private static final class FunCode extends Code {
    Info self;

    @Override
    public int run(int label, Fiber f) {
      return f.fault("REFUSED: dead-weak fun code entered by inspection");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info funInfo(String name, int formal) {
    FunCode code = new FunCode();
    Info info = Info.blockWithFormal(code, 0, Abi.FUNCTION, name, 0, formal, formal, 0, 0);
    code.self = info;
    return info;
  }

  private static long u32(Addr a, long off) {
    return a.readInt32OffAt(off) & 0xFFFF_FFFFL;
  }

  private static Con elemCon(String name) {
    Info info = Info.constructor(name, 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    return Con.make(info, new long[] {42L}, new Object[0]);
  }

  private static Weak mkWeak(Object key, Object value, Object action) {
    Fiber wf = fiber();
    int st = Weak.mk(wf, key, value, action);
    check("mk " + st, st == Abi.RETURN && wf.r[0] instanceof Weak);
    return (Weak) wf.r[0];
  }

  /** One unpack result, unfolded for assertions. */
  private static final class Unpacked {
    Addr struct;
    ByteArray bytes;
    HsArray array;
    long ordinal;
  }

  private static Unpacked unpack(String name, Weak weak) {
    Fiber f = fiber();
    int st = UnpackClosureOps.unpack(f, weak);
    check(name + " status", st == Abi.RETURN);
    check(name + " lanes", f.r[0] instanceof Addr && f.r[1] instanceof ByteArray
        && f.r[2] instanceof HsArray);
    check(name + " stack untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    Unpacked u = new Unpacked();
    u.struct = (Addr) f.r[0];
    u.bytes = (ByteArray) f.r[1];
    u.array = (HsArray) f.r[2];
    u.ordinal = u.bytes.readInt64(0);
    return u;
  }

  /** The full live triple, intact in slots 1..3 (slot 0 cfinalizers null). */
  private static void checkLive(String name, Unpacked u, Object key, Object value,
      Object action) {
    check(name + " tipe WEAK", u32(u.struct, 8) == 49 && u32(u.struct, 0) == 5
        && u32(u.struct, 4) == 0 && u32(u.struct, 12) == 0);
    check(name + " image five words", u.bytes.length() == 40 && u.bytes.isFrozen());
    check(name + " ptrs intact", u.array.length() == 4 && u.array.read(0) == null
        && u.array.read(1) == key && u.array.read(2) == value && u.array.read(3) == action);
    check(name + " ordinal nonzero", u.ordinal != 0);
  }

  /** The frozen DEAD_WEAK constr: header, six words, descriptor, no refs. */
  private static void checkDead(String name, Unpacked u) {
    check(name + " tipe CONSTR", u32(u.struct, 8) == 1 && u32(u.struct, 0) == 0
        && u32(u.struct, 4) == 5 && u32(u.struct, 12) == 0);
    check(name + " image six words", u.bytes.length() == 48 && u.bytes.isFrozen());
    check(name + " payload zero", u.bytes.readInt64(8) == 0L && u.bytes.readInt64(16) == 0L
        && u.bytes.readInt64(24) == 0L && u.bytes.readInt64(32) == 0L
        && u.bytes.readInt64(40) == 0L);
    check(name + " no references", u.array.length() == 0);
    check(name + " ordinal nonzero", u.ordinal != 0);
    // Tables-next-to-code (Utils.hsc dataConNames): Int32 offset word
    // before the struct, descriptor at struct+16+offset.
    long offset = u.struct.readInt32OffAt(-8) & 0xFFFF_FFFFL;
    check(name + " descriptor offset zero", offset == 0);
    byte[] want = {'D', 'E', 'A', 'D', '_', 'W', 'E', 'A', 'K'};
    boolean descriptor = true;
    for (int i = 0; i < want.length; i++) {
      descriptor &= u.struct.readInt8Off(16 + offset + i) == want[i];
    }
    descriptor &= u.struct.readInt8Off(16 + offset + want.length) == 0;
    check(name + " DEAD_WEAK descriptor", descriptor);
  }

  private static void livePositives(Weak weak, Object key, Object value, Object action) {
    Unpacked first = unpack("live", weak);
    checkLive("live", first, key, value, action);
    Unpacked second = unpack("live-again", weak);
    check("live canonical struct", second.struct == first.struct);
    check("live stable ordinal", second.ordinal == first.ordinal);
    check("live fresh bytes", second.bytes != first.bytes);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: UnpackDeadWeakCheck");
    }
    Con key = elemCon("DW.Key");
    Con value = elemCon("DW.Val");
    Pap action = Pap.ofFunction(funInfo("dw-action", 1));
    Weak weak = mkWeak(key, value, action);

    // (+) Positive: the live weak keeps its exact pinned WEAK layout.
    check("starts live", !Weak.heapDead(weak));
    livePositives(weak, key, value, action);

    // Regression: after the single death claim the same weak must
    // decode as a ConstrClosure-shaped DEAD_WEAK, never as a WEAK
    // with nulled slots (heap_weak: "dead Weak should be a
    // ConstrClosure").
    Fiber fin = fiber();
    check("finalize wins", Weak.finalizeExplicit(fin, weak) == Abi.RETURN && fin.w[0] == 1);
    check("now dead", Weak.heapDead(weak));
    Object[] view = Weak.activationView(weak);
    check("triple not retained", view[0] == null && view[1] == null && view[2] == null);
    Unpacked dead = unpack("dead", weak);
    checkDead("dead", dead);
    Unpacked deadAgain = unpack("dead-again", weak);
    checkDead("dead-again", deadAgain);
    check("dead canonical struct", deadAgain.struct == dead.struct);
    check("dead stable ordinal", deadAgain.ordinal == dead.ordinal);
    check("dead fresh bytes", deadAgain.bytes != dead.bytes);

    // (-) Negative: double death is a no-op loser and retains nothing.
    Fiber fin2 = fiber();
    check("double finalize loser",
        Weak.finalizeExplicit(fin2, weak) == Abi.RETURN && fin2.w[0] == 0
            && fin2.r[0] == Weak.DUMMY);
    checkDead("dead-after-double", unpack("dead-after-double", weak));
    view = Weak.activationView(weak);
    check("still not retained", view[0] == null && view[1] == null && view[2] == null);

    // (-) Race: unpack racing the death claim sees exactly one whole
    // shape per observation — intact WEAK triple or empty DEAD_WEAK,
    // never a torn mix (live type with nulled slots or dead type
    // carrying references).
    Con rKey = elemCon("DW.RaceKey");
    Con rValue = elemCon("DW.RaceVal");
    Pap rAction = Pap.ofFunction(funInfo("dw-race-action", 1));
    Weak raced = mkWeak(rKey, rValue, rAction);
    raceLeg(raced, rKey, rValue, rAction);

    System.out.println("UnpackDeadWeakCheck: " + passed + " checks passed");
  }

  private static void raceLeg(Weak raced, Object key, Object value, Object action)
      throws Exception {
    CountDownLatch start = new CountDownLatch(1);
    AtomicReference<String> failure = new AtomicReference<>();
    Thread killer = new Thread(() -> {
      try {
        start.await();
        Fiber f = fiber();
        Weak.finalizeExplicit(f, raced);
      } catch (Throwable t) {
        failure.compareAndSet(null, "killer: " + t);
      }
    });
    Thread reader = new Thread(() -> {
      try {
        start.await();
        for (int i = 0; i < 250 && failure.get() == null; i++) {
          Fiber f = fiber();
          if (UnpackClosureOps.unpack(f, raced) != Abi.RETURN) {
            failure.compareAndSet(null, "unpack refused: " + f.faultMessage());
            return;
          }
          Addr struct = (Addr) f.r[0];
          ByteArray bytes = (ByteArray) f.r[1];
          HsArray array = (HsArray) f.r[2];
          long type = u32(struct, 8);
          boolean live = type == 49 && array.length() == 4 && array.read(1) == key
              && array.read(2) == value && array.read(3) == action && bytes.length() == 40;
          boolean deadShape = type == 1 && u32(struct, 0) == 0 && u32(struct, 4) == 5
              && array.length() == 0 && bytes.length() == 48 && bytes.readInt64(8) == 0L
              && bytes.readInt64(40) == 0L;
          if (!live && !deadShape) {
            failure.compareAndSet(null, "torn shape at i=" + i + " type=" + type);
            return;
          }
        }
      } catch (Throwable t) {
        failure.compareAndSet(null, "reader: " + t);
      }
    });
    killer.start();
    reader.start();
    start.countDown();
    killer.join(10000);
    reader.join(10000);
    check("race threads finished", !killer.isAlive() && !reader.isAlive());
    check("race no torn read: " + failure.get(), failure.get() == null);
    check("race ends dead", Weak.heapDead(raced));
    checkDead("race-final", unpack("race-final", raced));
  }
}
