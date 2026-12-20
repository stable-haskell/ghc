// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Heap-overflow (out-of-heap) process-exit signal for a refused guest
 * allocation.
 *
 * <p>Native shape (pinned GHC RTS): an allocation that can never be
 * satisfied ({@code allocate()} overflow in {@code rts/sm/Storage.c}, or
 * the compact-block bound in {@code rts/sm/CNF.c}) calls
 * {@code reportHeapOverflow()} and then exits with
 * {@code EXIT_HEAPOVERFLOW} (251, {@code rts/include/Rts.h:310}):
 * {@code exitHeapOverflow()} in {@code rts/RtsUtils.c} is exactly
 * report-then-exit, and the report itself never exits (see #2592). The
 * overflow1 testsuite case pins the observable shape: stderr
 * {@code "<prog>: Out of memory\n\n"} and exit code 251.
 *
 * <p>On this target the primop allocation lanes
 * ({@link AllocationCharge#newByteArrayCharged} and its pinned/aligned
 * siblings, which the production lowering calls for {@code newByteArray#},
 * {@code newPinnedByteArray#}, and {@code newAlignedPinnedByteArray#})
 * refuse an over-capacity size before any allocation is attempted. This
 * signal carries that refusal to the process boundary ({@code Main}),
 * which emits the report via {@link HeapOverflowReportOps#reportOverflow(Fiber)}
 * and exits 251 — never a {@code ghc-jvm: fault:} diagnostic.
 *
 * <p>See Note [Heap-overflow exit] in {@code Main}.
 *
 * <p>Package-private by design: the signal is RTS-internal typed evidence
 * and must never surface as a public exception carrying a {@link Fiber}
 * (and with it the fiber's roots) to generated code or other packages.
 * Downstream of the scheduler fault arms the evidence travels only as the
 * package-private typed mark on the fiber ({@code Fiber.faultHeapOverflow}
 * / {@code Fiber.heapOverflowFault}), never as fault-message text.
 *
 * <p>The refusal keeps the {@link ArithmeticException} shape
 * ({@code "size " + n}, the {@link ByteArrayOps} capacity refusal) so
 * existing direct callers observe the identical throw type and message;
 * only the process-boundary mapping distinguishes this subclass. Negative
 * sizes are NOT translated here: they keep the
 * {@link IndexOutOfBoundsException} refusal, a host
 * {@link OutOfMemoryError} from an in-capacity backing reservation
 * propagates untranslated, and non-allocation {@code ByteArrayOps} lanes
 * (offsets, lengths) keep their plain refusals — only the three charged
 * allocation entry points mint this signal.
 */
final class HeapOverflowExit extends ArithmeticException {
  private static final long serialVersionUID = 1L;

  private final transient Fiber fiber;
  private final long size;

  /**
   * @param fiber the fiber whose allocation was refused (may be null only
   *     for a refusal minted without a fiber; the charged wrappers always
   *     pass their validated fiber)
   * @param size the refused payload size in bytes
   * @param cause the underlying guest capacity refusal
   *     ({@link ArithmeticException} {@code "size " + size}); never a host
   *     {@link OutOfMemoryError}, which is not translated
   */
  HeapOverflowExit(Fiber fiber, long size, Throwable cause) {
    super("size " + size);
    initCause(cause);
    this.fiber = fiber;
    this.size = size;
  }

  /** The fiber whose allocation was refused, or null. Package-private: the fiber must not escape as a public exception root carrier. */
  Fiber fiber() {
    return fiber;
  }

  /** The refused payload size in bytes. */
  long size() {
    return size;
  }
}
