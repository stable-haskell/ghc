// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodType;
import java.util.concurrent.atomic.AtomicInteger;

/** W303 triad: FFI malloc/cstring/memmove edges + SafeIo EINTR retry. */
public final class FfiCallbackW303Check {
  private static int passed;

  private FfiCallbackW303Check() {}

  public static void main(String[] args) {
    try {
      mallocEdges();
      cstringEdges();
      memmoveEdges();
      dynamicSigEdges();
      eintrRetry();
      System.out.println("ok FfiCallbackW303Check (" + passed + " checks)");
    } catch (Throwable t) {
      System.out.println("FAIL FfiCallbackW303Check: " + t);
      t.printStackTrace(System.out);
      System.exit(1);
    }
  }

  private static void mallocEdges() {
    Addr z1 = MallocOps.malloc(0);
    Addr z2 = MallocOps.malloc(0);
    ok("malloc(0) distinct owners", z1.owner != z2.owner);
    expect("malloc(0) write refuses", RuntimeException.class, () -> z1.writeInt8Off(0, (byte) 1));
    MallocOps.free(z1);
    MallocOps.free(z1); // double-free: idempotent no-op
    MallocOps.free(null);
    MallocOps.free(Addr.nullAddr());
    MallocOps.free(z2);
    passed += 2;
    Addr c0 = MallocOps.calloc(0, 8);
    Addr c1 = MallocOps.calloc(8, 0);
    MallocOps.free(c0);
    MallocOps.free(c1);
    passed++;
    Addr p = MallocOps.realloc(z2Copy(), 8);
    p.writeInt8Off(0, (byte) 65);
    Addr shrunk = MallocOps.realloc(p, 3);
    ok("realloc shrink preserves prefix", shrunk.readInt8Off(0) == 65);
    expect("realloc negative refuses", IllegalStateException.class, () -> MallocOps.realloc(shrunk, -1));
    ok("old segment usable after refused realloc", shrunk.readInt8Off(0) == 65);
    Addr gone = MallocOps.realloc(shrunk, 0);
    ok("realloc(p,0) answers nullAddr", gone == Addr.nullAddr());
    expect("realloc(p,0) freed the owner", RuntimeException.class, () -> shrunk.readInt8Off(0));
    {
      Addr q = MallocOps.malloc(4);
      MallocOps.free(q);
      expect("realloc closed refuses", IllegalStateException.class, () -> MallocOps.realloc(q, 8));
      expect("malloc negative refuses", IllegalStateException.class, () -> MallocOps.malloc(-1));
      expect("calloc negative refuses", IllegalStateException.class, () -> MallocOps.calloc(-1, 8));
      expect("calloc overflow refuses", IllegalStateException.class,
          () -> MallocOps.calloc(Long.MAX_VALUE, 2));
    }
  }

  private static Addr z2Copy() {
    return MallocOps.malloc(0);
  }

  private static void cstringEdges() {
    // cgrun066 shape: static "ff" literal.
    Addr lit = Addr.staticBytes(new byte[] {'f', 'f'});
    eq("strlen static ff", CStringOps.strlen(lit), 2);
    ok("decode static ff", CStringOps.decodeCString(lit).equals("ff"));
    Addr empty = Addr.staticBytes(new byte[0]);
    eq("strlen empty static", CStringOps.strlen(empty), 0);
    Addr buf = MallocOps.malloc(3);
    try {
      buf.writeInt8Off(0, (byte) 'f');
      buf.writeInt8Off(1, (byte) 'f');
      buf.writeInt8Off(2, (byte) 0);
      eq("strlen native ff", CStringOps.strlen(buf), 2);
      ok("decode native ff", CStringOps.decodeCString(buf).equals("ff"));
    } finally {
      MallocOps.free(buf);
    }
    Addr unterminated = MallocOps.malloc(2);
    try {
      unterminated.writeInt8Off(0, (byte) 'a');
      unterminated.writeInt8Off(1, (byte) 'b');
      expect("strlen unterminated native refuses", RuntimeException.class,
          () -> CStringOps.strlen(unterminated));
    } finally {
      MallocOps.free(unterminated);
    }
    Addr zero = MallocOps.malloc(0);
    try {
      expect("strlen malloc(0) refuses (no NUL)", RuntimeException.class, () -> CStringOps.strlen(zero));
    } finally {
      MallocOps.free(zero);
    }
  }

  private static void memmoveEdges() {
    try (NativeSegment owner = new NativeSegment(12)) {
      owner.segment().set(java.lang.foreign.ValueLayout.JAVA_BYTE, 0L, (byte) 1);
      for (int i = 1; i < 8; i++) {
        owner.segment().set(java.lang.foreign.ValueLayout.JAVA_BYTE, (long) i, (byte) (i + 1));
      }
      MemMoveOps.move(owner.addr(2), owner.addr(0), 6); // right overlap
      ok("memmove right overlap", owner.segment().get(java.lang.foreign.ValueLayout.JAVA_BYTE, 2L) == 1
          && owner.segment().get(java.lang.foreign.ValueLayout.JAVA_BYTE, 7L) == 6);
      MemMoveOps.move(owner.addr(0), owner.addr(2), 6); // left overlap
      ok("memmove left overlap", owner.segment().get(java.lang.foreign.ValueLayout.JAVA_BYTE, 0L) == 1
          && owner.segment().get(java.lang.foreign.ValueLayout.JAVA_BYTE, 5L) == 6);
      Addr d = owner.addr(0);
      // Regression: pure/managed carriers refuse even at zero length.
      expect("move pure src at 0 refuses", IllegalStateException.class,
          () -> MemMoveOps.move(d, Addr.pure(0), 0));
      expect("move pure dst at 0 refuses", IllegalStateException.class,
          () -> MemMoveOps.move(Addr.pure(0), d, 0));
      expect("move managed src at 0 refuses", IllegalStateException.class,
          () -> MemMoveOps.move(d, Addr.managedAddr(new Object()), 0));
      expect("move null src at 0 refuses", IllegalArgumentException.class,
          () -> MemMoveOps.move(d, null, 0));
      expect("compare pure at 0 refuses", IllegalStateException.class,
          () -> MemMoveOps.compare(Addr.pure(5), d, 0));
      eq("compare null,null at 0 is 0", MemMoveOps.compare(null, null, 0), 0);
      expect("fill pure dst refuses", RuntimeException.class, () -> MemMoveOps.fill(Addr.pure(0), 65, 1));
      MemMoveOps.fill(owner.addr(12), 65, 0); // zero fill at end: legal no-op
      passed++;
      eq("no leases leak", NativeOpLease.leasedCount(owner), 0);
    }
  }

  private static void dynamicSigEdges() {
    FfiNative.DynamicSig a = FfiNative.parseDynamicSig("addr,int32->int32", 2);
    ok("dynamic legacy spelling", a.rawArgReps().length == 2 && a.rawArgReps()[0].equals("addr"));
    FfiNative.DynamicSig b = FfiNative.parseDynamicSig("int32->int32", 2);
    ok("dynamic plan spelling", b.rawArgReps().length == 2 && b.rawArgReps()[0].equals("addr")
        && b.rawArgReps()[1].equals("int32"));
    FfiNative.DynamicSig c = FfiNative.parseDynamicSig("->void#", 1);
    ok("dynamic nullary", c.rawArgReps().length == 1 && c.resRep().equals("void#"));
    expect("dynamic arity mismatch refuses", IllegalStateException.class,
        () -> FfiNative.parseDynamicSig("int32->int32", 3));
    expect("dynamic malformed refuses", IllegalStateException.class,
        () -> FfiNative.parseDynamicSig("int32", 1));
    expect("dynamic empty result refuses", IllegalStateException.class,
        () -> FfiNative.parseDynamicSig("int32->", 2));
    ok("targetSegment null", FfiNative.targetSegment(null) == java.lang.foreign.MemorySegment.NULL);
    ok("targetSegment zero", FfiNative.targetSegment(0L) == java.lang.foreign.MemorySegment.NULL);
    ok("bootstrap bases cached", FfiDowncallBootstrap.hasCachedBasesForTest());
    ok("bootstrap scalar shape",
        FfiDowncallBootstrap.adapterShapeForTest(MethodType.methodType(long.class, long.class))
            .equals("scalar-1"));
    expect("bootstrap null sig refuses", IllegalArgumentException.class,
        () -> FfiDowncallBootstrap.bootstrapPlan0(null, "strlen", MethodType.methodType(long.class), null));
  }

  private static void eintrRetry() {
    AtomicInteger calls = new AtomicInteger();
    long rc = SafeIoOps.retryOnEintr(() -> {
      if (calls.incrementAndGet() < 3) {
        DeviceErrno.set(DeviceErrno.EINTR);
        return -1L;
      }
      return 7L;
    });
    eq("EINTR retried to success", rc, 7);
    eq("EINTR retry call count", calls.get(), 3);
    AtomicInteger calls2 = new AtomicInteger();
    long rc2 = SafeIoOps.retryOnEintr(() -> {
      calls2.incrementAndGet();
      DeviceErrno.set(11); // EAGAIN: not retried
      return -1L;
    });
    eq("EAGAIN not retried result", rc2, -1);
    eq("EAGAIN not retried calls", calls2.get(), 1);
    AtomicInteger calls3 = new AtomicInteger();
    long rc3 = SafeIoOps.retryOnEintr(() -> {
      calls3.incrementAndGet();
      return -5L; // legitimate negative data, errno irrelevant
    });
    eq("negative data untouched", rc3, -5);
    eq("negative data call count", calls3.get(), 1);
  }

  private static void ok(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError(name);
    }
    passed++;
  }

  private static void eq(String name, long actual, long expected) {
    if (actual != expected) {
      throw new AssertionError(name + ": expected " + expected + " got " + actual);
    }
    passed++;
  }

  private static void expect(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        passed++;
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }
}
