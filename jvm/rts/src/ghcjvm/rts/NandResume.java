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
 *
 * <p>See Note [B3 Message Link Inline Budget] in {@link Linker}: both the
 * {@code info(int)} dispatch and the {@code run} fault leg carry zero
 * {@code invokedynamic} string concatenation, so the label refusal rides
 * the cold {@link #refuseLabel} builder below (message byte-identical).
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
      // See Note [B3 Message Link Inline Budget] in Linker.
      default -> throw refuseLabel(label);
    };
  }

  /**
   * Cold label-refusal builder (See Note [B3 Message Link Inline Budget]
   * in {@link Linker}): the only string concatenation on the
   * {@code info(int)} / {@code run} paths lives here, never in the hot
   * dispatch. Message byte-identical to the pre-B3 inline string.
   */
  private static IllegalArgumentException refuseLabel(int label) {
    return new IllegalArgumentException(refuseLabelMessage(label));
  }

  /**
   * Cold label-message builder (See Note [B3 Message Link Inline Budget]
   * in {@link Linker}): the fault leg of {@link #run} reports through
   * {@link Fiber#fault} without constructing an exception object, so the
   * message concatenation lives here, never in the hot dispatch.
   */
  private static String refuseLabelMessage(int label) {
    return "NandResume label " + label;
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
      // See Note [B3 Message Link Inline Budget] in Linker.
      return fiber.fault(refuseLabelMessage(label));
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
