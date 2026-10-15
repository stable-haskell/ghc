// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * One-attempt resume point for the adopted NAND RMW primops.
 *
 * <p>The compiler seeds {@code r[0]} with the carrier, {@code w[0]} with the
 * operand, {@code w[1]} with the array word index (zero for Addr), and
 * {@code w[2]} with the current witness. Each invocation performs exactly one
 * strong CX. A mismatch records the live witness and yields to the scheduler;
 * a match publishes the old value and returns through the caller continuation.
 * The next Info and registers are the complete retry state, so no Java local,
 * Pin, or MemorySegment survives a yield.
 */
public final class NandResume extends Code implements ResumePoint {
  private static final int ADDR_LABEL = 0;
  private static final int ARRAY_LABEL = 1;

  private static final NandResume CODE = new NandResume();
  private static final Info ADDR = Info.block(
      CODE, ADDR_LABEL, Abi.RETURN_POINT, "<nand-addr-resume>", 3, 1, 0, 0);
  private static final Info ARRAY = Info.block(
      CODE, ARRAY_LABEL, Abi.RETURN_POINT, "<nand-array-resume>", 3, 1, 0, 0);

  private NandResume() {}

  public static Info addrFrame() {
    return ADDR;
  }

  public static Info arrayFrame() {
    return ARRAY;
  }

  @Override
  public Info info() {
    return ADDR;
  }

  @Override
  public Info info(int label) {
    return switch (label) {
      case ADDR_LABEL -> ADDR;
      case ARRAY_LABEL -> ARRAY;
      default -> throw new IllegalArgumentException("NandResume label " + label);
    };
  }

  @Override
  public int run(int label, Fiber fiber) {
    long expected = fiber.w[2];
    long witness;
    if (label == ADDR_LABEL) {
      witness = AtomicNandOps.addr((Addr) fiber.r[0], fiber.w[0], expected);
    } else if (label == ARRAY_LABEL) {
      witness = AtomicNandOps.array(fiber.r[0], fiber.w[1], fiber.w[0], expected);
    } else {
      return fiber.fault("NandResume label " + label);
    }

    if (witness != expected) {
      fiber.w[2] = witness;
      Object carrier = fiber.r[0];
      // The resume Info advertises only the carrier reference. Drop stale
      // result/reference slots while retaining r[0] across the safe point.
      fiber.clearResultBank();
      fiber.r[0] = carrier;
      return Abi.YIELD;
    }

    // A matching witness proves the strong CX succeeded. Publish its OLD
    // value once, then clear the input carrier because this primop returns no
    // reference result. There is deliberately no yield after this effect.
    fiber.w[0] = witness;
    fiber.clearResultBank();
    return Abi.RETURN;
  }
}
