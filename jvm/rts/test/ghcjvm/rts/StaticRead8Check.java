// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Static one-byte loads: value, terminator, bounds, and unchanged profile gates. */
public final class StaticRead8Check {
  private StaticRead8Check() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void bounds(String name, Runnable operation) {
    try {
      operation.run();
    } catch (IndexOutOfBoundsException expected) {
      check(name, true);
      return;
    }
    throw new AssertionError(name + ": missing IndexOutOfBoundsException");
  }

  private static void refused(String name, Runnable operation) {
    try {
      operation.run();
    } catch (IllegalStateException expected) {
      check(name, expected.getMessage() != null && expected.getMessage().startsWith("REFUSED:"));
      return;
    }
    throw new AssertionError(name + ": missing REFUSED IllegalStateException");
  }

  public static void main(String[] args) {
    byte[] original = {0, 0x7f, (byte) 0x80, (byte) 0xff};
    Addr base = Addr.staticBytes(original);
    original[0] = 42;
    int[] signed = {0, 127, -128, -1};
    int[] unsigned = {0, 127, 128, 255};
    for (int i = 0; i < signed.length; i++) {
      check("static-signed-" + i, base.readInt8Off(i) == signed[i]);
      check("static-unsigned-" + i, (base.readInt8Off(i) & 0xff) == unsigned[i]);
    }
    check("static-base1-offset1", base.plus(1).readInt8Off(1) == (byte) 0x80);
    check("static-base2-offset-negative1", base.plus(2).readInt8Off(-1) == 127);
    check("static-terminator-at-length", base.readInt8Off(4) == 0);
    check("static-shifted-terminator", base.plus(3).readInt8Off(1) == 0);
    check("static-terminator-base", base.plus(4).readInt8Off(0) == 0);
    check("static-empty-terminator", Addr.staticBytes(new byte[0]).readInt8Off(0) == 0);

    bounds("static-negative-offset", () -> base.readInt8Off(-1));
    bounds("static-past-terminator", () -> base.readInt8Off(5));
    bounds("static-negative-base", () -> base.plus(-1).readInt8Off(0));
    bounds("static-base-past-terminator", () -> base.plus(5).readInt8Off(0));
    bounds("static-positive-add-overflow", () -> base.plus(Long.MAX_VALUE).readInt8Off(1));
    // These wrap to VALID offsets 0/1 if the read uses unchecked addition.
    bounds("static-negative-add-overflow-zero",
        () -> base.plus(Long.MIN_VALUE).readInt8Off(Long.MIN_VALUE));
    bounds("static-negative-add-overflow-one",
        () -> base.plus(Long.MIN_VALUE + 1).readInt8Off(Long.MIN_VALUE));

    check("static-input-copy", base.readInt8Off(0) == 0);
    byte[] exported = base.staticPayload();
    exported[1] = 42;
    check("static-output-copy", base.readInt8Off(1) == 127);
    check("static-payload-length-unchanged", base.staticPayload().length == 4);
    refused("static-write-payload", () -> base.writeInt8Off(0, (byte) 99));
    refused("static-write-terminator", () -> base.writeInt8Off(4, (byte) 99));
    check("static-refused-write-preserves-byte", base.readInt8Off(0) == 0);
    refused("pure-read", () -> Addr.pure(0).readInt8Off(0));
    refused("managed-read", () -> Addr.managedAddr(new Object()).readInt8Off(0));

    Addr closed;
    try (NativeSegment segment = new NativeSegment(4)) {
      byte[] payload = {0, 0x7f, (byte) 0x80, (byte) 0xff};
      for (int i = 0; i < payload.length; i++) {
        segment.setByte(i, payload[i]);
      }
      Addr nativeBase = segment.addr(0);
      for (int i = 0; i < signed.length; i++) {
        check("native-signed-" + i, nativeBase.readInt8Off(i) == signed[i]);
      }
      check("native-base1-offset1", nativeBase.plus(1).readInt8Off(1) == (byte) 0x80);
      bounds("native-no-synthetic-terminator", () -> nativeBase.readInt8Off(4));
      bounds("native-negative-offset", () -> nativeBase.readInt8Off(-1));
      closed = nativeBase;
    }
    refused("native-closed-read", () -> closed.readInt8Off(0));
    System.out.println("static-read8-checks " + checks);
  }
}
