// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.nio.ByteBuffer;

/** GHC allocaBytes fills a pinned address before a pure consumer indexes it. */
public final class PinnedCharIndexCheck {
  private PinnedCharIndexCheck() {}

  private static void check(boolean ok, String what) {
    if (!ok) {
      throw new AssertionError(what);
    }
  }

  private static void refused(Runnable read, String what) {
    try {
      read.run();
    } catch (IllegalStateException ex) {
      check(ex.getMessage().startsWith("REFUSED:"), what + ": " + ex);
      return;
    }
    throw new AssertionError(what + " accepted");
  }

  private static Addr contents(long n) {
    return ByteArrayOps.byteArrayContents(ByteArrayOps.freeze(ByteArrayOps.newPinnedByteArray(n)));
  }

  public static void main(String[] args) {
    check(!Boolean.getBoolean("ghcjvm.allowUserFfi"), "pure profile required");
    // cgrun066 uses withCStringLen, without a terminating NUL.
    Addr a = contents(2);
    a.writeInt8Off(0, (byte) 'f');
    a.writeInt8Off(1, (byte) 'f');
    long h = 0;
    for (int i = 0; i < 2; i++) {
      h = (a.readCharOff(i) + h * 128) % 4091;
    }
    check(h == 885, "cgrun066 hash");
    Addr b = contents(3);
    b.writeInt8Off(0, (byte) 0xff);
    b.writeInt8Off(1, (byte) 0);
    b.writeInt8Off(2, (byte) 0x80);
    check(b.plus(2).readCharOff(-2) == 255, "unsigned byte");
    check(Addr.indexCharOffAddr(b.owner, b.token + 1, 1) == 128, "last byte");
    check(Addr.readCharOff(b.owner, b.token, 1) == 0, "embedded NUL");
    refused(() -> b.readCharOff(-1), "before start");
    refused(() -> b.readCharOff(3), "one past a length-delimited span");
    refused(() -> Addr.indexCharOffAddr(a.owner, a.token, 3), "envelope padding");
    refused(() -> Addr.indexCharOffAddr(b.owner, Long.MAX_VALUE, 1), "overflow");
    refused(() -> contents(0).readCharOff(0), "empty span");
    refused(() -> Addr.pure(1).readCharOff(0), "pure address");
    ((NativeSegment) b.owner).markNativeTouched();
    refused(() -> b.readCharOff(0), "potential C writer");
    NativeSegment ordinary = new NativeSegment(2);
    try {
      refused(() -> ordinary.addr(0).readCharOff(0), "mutable native allocation");
    } finally {
      ordinary.close();
    }
    refused(() -> Addr.indexCharOffAddr(ordinary, 0, 0), "closed allocation");
    NativeSegment direct = NativeSegment.borrowPinnedBuffer(ByteBuffer.allocateDirect(3));
    refused(() -> direct.addr(0).readCharOff(0), "unproven direct storage");
    try (Arena arena = Arena.ofConfined()) {
      NativeSegment external = NativeSegment.borrowExternal(arena.allocate(2));
      refused(() -> external.addr(0).readCharOff(0), "external owner");
    }
    check(Addr.staticBytes(new byte[] {65}).readCharOff(1) == 0, "literal terminator");
    check(NativeSegment.readOnlyBytes(new byte[] {66}).addr(0).readCharOff(1) == 0,
        "snapshot terminator");
    System.out.println("PinnedCharIndexCheck passed");
  }
}
