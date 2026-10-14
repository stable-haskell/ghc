// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.lang.invoke.VarHandle;
import java.nio.ByteOrder;

/** Width-specific CAS helpers for the admitted 32/64-bit Addr primops. */
public final class NarrowAddrCasOps {
  private static final VarHandle VH_WORD32_ATOMIC =
      ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()).varHandle();

  private NarrowAddrCasOps() {}

  /** One strong 32-bit compare-and-exchange; the returned witness is unsigned. */
  public static long casWord32(Addr address, long expected, long update) {
    NativeSegment segment = checkedLane(address, 4, "atomicCasWord32Addr#");
    address.refuseIfLiftedIntersect("atomicCasWord32Addr#", address.token, 4);
    int witness = (int) VH_WORD32_ATOMIC.compareAndExchange(
        segment.segment(), address.token, (int) expected, (int) update);
    return Integer.toUnsignedLong(witness);
  }

  /** One strong 64-bit compare-and-exchange, delegated to the frozen word lane. */
  public static long casWord64(Addr address, long expected, long update) {
    checkedLane(address, 8, "atomicCasWord64Addr#");
    address.refuseIfLiftedIntersect("atomicCasWord64Addr#", address.token, 8);
    return address.casWord(expected, update);
  }

  private static NativeSegment checkedLane(Addr address, int width, String operation) {
    if (address == null) {
      throw new IllegalStateException("REFUSED: " + operation + " on null Addr");
    }
    if (address.profile != Addr.Profile.NATIVE) {
      throw new IllegalStateException("REFUSED: " + operation + " requires NATIVE Addr");
    }
    if (!(address.owner instanceof NativeSegment segment)) {
      throw new IllegalStateException("REFUSED: " + operation + " has no native owner");
    }
    var memory = segment.segment(); // also refuses a closed owner
    long size = segment.byteSize();
    long token = address.token;
    if (token < 0 || token > size - width) {
      throw new IndexOutOfBoundsException(operation + " lane out of span: " + token);
    }
    if (memory.isReadOnly()) {
      throw new IllegalStateException("REFUSED: " + operation + " on read-only native storage");
    }
    final long absolute;
    try {
      absolute = Math.addExact(segment.baseAddress(), token);
    } catch (ArithmeticException overflow) {
      throw new IndexOutOfBoundsException(operation + " absolute address overflow");
    }
    if ((absolute & (width - 1L)) != 0) {
      throw new IndexOutOfBoundsException(operation + " absolute address is not "
          + width + "-byte aligned");
    }
    return segment;
  }
}
