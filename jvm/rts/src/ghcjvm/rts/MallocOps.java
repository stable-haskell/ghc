// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * C {@code malloc/free} pairing over host-managed native segments (INV-HEAP-001).
 *
 * <p>{@code malloc(bytes)} answers {@code ccall unsafe (word64,void#)->addr} with a fresh
 * zero-offset {@link Addr} over {@code new NativeSegment(bytes)} (shared arena, owner-rooted:
 * the segment stays alive exactly while the {@code Addr} is reachable). This is
 * deliberately NOT libc malloc: unfreed memory is reclaimed by the host instead of leaking,
 * which is unobservable except through RSS. A negative {@code bytes} (a huge C {@code
 * size_t} that cannot be represented) is refused loudly, never wrapped. {@code malloc(0)}
 * yields a legal empty segment (target-defined; C leaves it implementation-defined).
 *
 * <p>{@code free(ptr)} answers {@code ccall unsafe (addr,void#)->[]} by closing the owner
 * segment, so use-after-free throws instead of corrupting memory. Faithful C edges: {@code
 * free(NULL)} (Java {@code null} or {@link Addr#nullAddr()}) is a silent no-op. Target-defined
 * leniency: double-free is a silent no-op through the idempotent close (C calls it
 * undefined behavior; this target never makes it memory-unsafe). Freeing a borrowed or
 * non-native {@code Addr} keeps the owner's loud refusal (fail closed on non-malloc
 * pointers). In-flight safe-io leases keep the existing {@link NativeSegment#close} refusal.
 *
 * <p>No errno: neither leg touches {@link DeviceErrno}. No FFM table rows: allocation rides
 * the existing {@link NativeSegment} constructor.
 */
public final class MallocOps {
  private MallocOps() {}

  /**
   * {@code malloc}: a fresh owner-rooted native {@link Addr} over {@code bytes} bytes. See
   * the class note for the negative-size refusal and the {@code malloc(0)} rule.
   */
  public static Addr malloc(long bytes) {
    if (bytes < 0) {
      throw new IllegalStateException("REFUSED: malloc of negative size " + bytes);
    }
    return new NativeSegment(bytes).addr(0);
  }

  /**
   * {@code free}: closes the owner segment of {@code ptr}; {@code null}/{@code nullAddr()}
   * is a silent no-op. See the class note for double-free and non-malloc behavior.
   */
  public static void free(Addr ptr) {
    if (ptr == null || (ptr.profile == Addr.Profile.PURE && ptr.token == 0L)) {
      return;
    }
    if (!(ptr.owner instanceof NativeSegment seg)) {
      throw new IllegalStateException("REFUSED: free of non-native Addr");
    }
    seg.close();
  }
}
