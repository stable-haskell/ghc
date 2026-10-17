// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.util.Map;

/** Focused boundaries, profiles, lifted cells, and leases for cstringLength#. */
public final class CStringLengthCheck {
  private static int checks;

  private CStringLengthCheck() {}

  public static void main(String[] args) {
    staticCases();
    nativeCases();
    invalidCases();
    System.out.println("ok CStringLengthCheck (" + checks + " checks)");
  }

  private static void staticCases() {
    eq("static empty", CStringOps.strlen(Addr.staticBytes(new byte[0])), 0);
    eq("static ASCII", CStringOps.strlen(Addr.staticBytes(new byte[] {'h', 'i', 0, 'x'})), 2);
    eq("static embedded NUL", CStringOps.strlen(Addr.staticBytes(new byte[] {'a', 0, 'b'})), 1);
    eq("static virtual terminator", CStringOps.strlen(Addr.staticBytes(new byte[] {'a', 'b'})), 2);
    Addr suffix = Addr.staticBytes(new byte[] {'x', 'a', 'b', 0, 'z'}).plus(1);
    eq("static suffix offset", CStringOps.strlen(suffix), 2);
    eq("static end offset", CStringOps.strlen(Addr.staticBytes(new byte[] {1}).plus(1)), 0);
    expect("static invalid offset", IndexOutOfBoundsException.class,
        () -> CStringOps.strlen(Addr.staticBytes(new byte[1]).plus(2)));
  }

  private static void nativeCases() {
    try (NativeSegment owner = new NativeSegment(8)) {
      put(owner, 0, 'a', 'b', 0, 'z', 0, 0, 0, 0);
      eq("mutable native accepted", CStringOps.strlen(owner.addr(0)), 2);
      eq("native suffix offset", CStringOps.strlen(owner.addr(1)), 1);
      eq("native last byte NUL", CStringOps.strlen(owner.addr(7)), 0);
      eq("native lease released after success", NativeOpLease.leasedCount(owner), 0);
    }
    try (NativeSegment owner = new NativeSegment(4)) {
      put(owner, 0, 'a', 0, 'c', 0);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      owner.setLiftedCells(new NativeSegment.StablePtrCellTable(
          Map.of(2L, new NativeSegment.StablePtrCell(carrier))));
      try {
        eq("NUL before lifted cell", CStringOps.strlen(owner.addr(0)), 1);
        owner.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(1L, new NativeSegment.StablePtrCell(carrier))));
        expect("lifted byte before NUL refused", IllegalStateException.class,
            () -> CStringOps.strlen(owner.addr(0)));
        eq("lifted refusal releases lease", NativeOpLease.leasedCount(owner), 0);
      } finally {
        owner.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    NativeSegment unterminated = new NativeSegment(3);
    put(unterminated, 0, 'x', 'y', 'z');
    expect("unterminated native refused", IndexOutOfBoundsException.class,
        () -> CStringOps.strlen(unterminated.addr(0)));
    expect("native end offset requires actual in-span NUL", IndexOutOfBoundsException.class,
        () -> CStringOps.strlen(unterminated.addr(3)));
    eq("unterminated failure releases lease", NativeOpLease.leasedCount(unterminated), 0);
    unterminated.close();
    check("close succeeds after scan lease released");

    NativeSegment readOnly = NativeSegment.readOnlyBytes(new byte[] {'r', 0, 's'});
    eq("read-only native accepted", CStringOps.strlen(readOnly.addr(0)), 1);
    eq("read-only lease released", NativeOpLease.leasedCount(readOnly), 0);
  }

  private static void invalidCases() {
    expect("null refused", IllegalStateException.class, () -> CStringOps.strlen(null));
    expect("PURE refused", IllegalStateException.class, () -> CStringOps.strlen(Addr.pure(0)));
    expect("MANAGED refused", IllegalStateException.class,
        () -> CStringOps.strlen(Addr.managedAddr(new Object())));
    NativeSegment owner = new NativeSegment(2);
    expect("negative NATIVE offset refused", IllegalStateException.class,
        () -> CStringOps.strlen(owner.addr(-1)));
    expect("past-end NATIVE offset refused", IllegalStateException.class,
        () -> CStringOps.strlen(owner.addr(3)));
    expect("overflow-sized NATIVE offset refused", IllegalStateException.class,
        () -> CStringOps.strlen(Addr.nativeAddr(owner, Long.MAX_VALUE)));
    eq("invalid offset leaves no lease", NativeOpLease.leasedCount(owner), 0);
    owner.close();

    NativeSegment closed = new NativeSegment(1);
    Addr old = closed.addr(0);
    closed.close();
    expect("closed owner refused", IllegalStateException.class, () -> CStringOps.strlen(old));
  }

  private static void put(NativeSegment owner, int at, int... values) {
    for (int i = 0; i < values.length; i++) {
      owner.segment().set(ValueLayout.JAVA_BYTE, at + i, (byte) values[i]);
    }
  }

  private static void eq(String name, long actual, long expected) {
    if (actual != expected) {
      throw new AssertionError(name + ": expected " + expected + " got " + actual);
    }
    check(name);
  }

  private static void check(String name) {
    checks++;
    System.out.println("ok " + name);
  }

  private static void expect(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        check(name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }
}
