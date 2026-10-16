// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Standalone checks for the empty-region compact slice ({@link CompactRegionOps} over {@link
 * CompactRegion} carriers): the pinned {@code new0 -> 4096, resize0 -> 8192, resize0 -> 12288}
 * chain, region independence, rounding, clamp bounds, allocator-not-used reporting, the
 * pinned unsigned wrap/clamp policy, zero-block refusal, carrier refusal, failure atomicity,
 * managed-reservation ownership (not just
 * counters), sequential equivalence with {@link CompactBlockAccounting}, and a deterministic
 * concurrent-resize linearization check.
 *
 * <p>No compact graph operation is implemented or claimed here; the other eight compact primops
 * have no entry points and stay refused.
 */
public final class CompactRegionCheck {
  private CompactRegionCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void eq(String name, long actual, long expected) {
    if (actual != expected) {
      throw new AssertionError(name + ": expected " + expected + " got " + actual);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action,
      String detail) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        throw new AssertionError(
            name + ": expected " + type.getSimpleName() + " got " + failure, failure);
      }
      if (detail != null
          && (failure.getMessage() == null || !failure.getMessage().contains(detail))) {
        throw new AssertionError(name + ": message lacks '" + detail + "': " + failure);
      }
      checks++;
      System.out.println("ok " + name);
      return;
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static CompactRegion carrier(Object region) {
    if (!(region instanceof CompactRegion target)) {
      throw new AssertionError("expected CompactRegion carrier, got " + region);
    }
    return target;
  }

  /** Pins managed-reservation ownership: group count, distinct storage, bytes equal size. */
  private static void ownership(String name, Object region, int groups, long size) {
    CompactRegion target = carrier(region);
    eq(name + " size", CompactRegionOps.size(region), size);
    eq(name + " groups", target.groupCount(), groups);
    eq(name + " owned bytes equal size", target.ownedBytes(), size);
    for (int i = 0; i < groups; i++) {
      byte[] reservation = target.reservation(i);
      if (reservation == null || reservation.length % 4096 != 0 || reservation.length <= 0) {
        throw new AssertionError(name + " group " + i + " not a block reservation");
      }
      for (int j = i + 1; j < groups; j++) {
        if (reservation == target.reservation(j)) {
          throw new AssertionError(name + " groups " + i + " and " + j + " alias storage");
        }
      }
    }
    checks++;
    System.out.println("ok " + name + " reservations distinct and block-sized");
  }

  public static void main(String[] args) throws Throwable {
    // Pinned empty-region chain.
    Object region = CompactRegionOps.newRegion(0);
    ownership("new0", region, 1, 4096L);
    eq("new0 auto", carrier(region).accounting().autoBlockWords(), 512L);
    CompactRegionOps.resize(region, 0);
    ownership("resize0", region, 2, 8192L);
    CompactRegionOps.resize(region, 0);
    ownership("resize0-again", region, 3, 12288L);
    eq("resize0-again auto", carrier(region).accounting().autoBlockWords(), 512L);

    // Repeated zero-resize grows by exactly one block per call.
    Object rep = CompactRegionOps.newRegion(0);
    for (int i = 1; i <= 5; i++) {
      CompactRegionOps.resize(rep, 0);
      eq("repeated zero-resize step " + i, CompactRegionOps.size(rep), (1L + i) * 4096L);
    }
    eq("repeated zero-resize groups", carrier(rep).groupCount(), 6);

    // Independent regions: resizing one never moves the other.
    Object left = CompactRegionOps.newRegion(0);
    Object right = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(left, 0);
    eq("independent left", CompactRegionOps.size(left), 8192L);
    eq("independent right", CompactRegionOps.size(right), 4096L);
    eq("independent left groups", carrier(left).groupCount(), 2);
    eq("independent right groups", carrier(right).groupCount(), 1);
    check("independent storage", carrier(left).reservation(0) != carrier(right).reservation(0));

    // Rounding boundaries (104-byte new overhead, 24-byte resize overhead).
    eq("new exact-fill 3992", CompactRegionOps.size(CompactRegionOps.newRegion(3992)), 4096L);
    eq("new exact-fill+1 3993", CompactRegionOps.size(CompactRegionOps.newRegion(3993)), 8192L);
    Object roundDown = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(roundDown, 4072);
    eq("resize exact-fill 4072", CompactRegionOps.size(roundDown), 8192L);
    Object roundUp = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(roundUp, 4073);
    eq("resize exact-fill+1 4073", CompactRegionOps.size(roundUp), 12288L);

    // Allocator size, never used bytes.
    eq("allocator not used new(100)", CompactRegionOps.size(CompactRegionOps.newRegion(100)),
        4096L);

    // Clamp bounds: 252-block maximum, 129024-word autosize cap.
    Object bigNew = CompactRegionOps.newRegion(10_000_000);
    ownership("clamp new", bigNew, 1, 1032192L);
    eq("clamp new auto", carrier(bigNew).accounting().autoBlockWords(), 129024L);
    Object bigResize = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(bigResize, 50_000_000);
    eq("clamp resize total", CompactRegionOps.size(bigResize), 1036288L);
    eq("clamp resize auto", carrier(bigResize).accounting().autoBlockWords(), 129024L);

    // Shrink still appends a group and lowers the autosize.
    Object shrink = CompactRegionOps.newRegion(10_000_000);
    CompactRegionOps.resize(shrink, 0);
    ownership("shrink appends", shrink, 2, 1036288L);
    eq("shrink lowers auto", carrier(shrink).accounting().autoBlockWords(), 512L);
    Object shrinkTwo = CompactRegionOps.newRegion(10_000_000);
    CompactRegionOps.resize(shrinkTwo, 4073);
    ownership("shrink appends 2-block group", shrinkTwo, 2, 1040384L);

    // Sequential equivalence with the committed pure helper over a scripted sequence.
    Object scripted = CompactRegionOps.newRegion(3993);
    CompactBlockAccounting.Region expect = CompactBlockAccounting.newRegion(3993);
    long[] script = {4073, 10_000_000, 0, 100};
    for (long requested : script) {
      CompactRegionOps.resize(scripted, requested);
      expect = CompactBlockAccounting.resize(expect, requested);
    }
    CompactBlockAccounting.Region actual = carrier(scripted).accounting();
    check("scripted accounting equals helper", actual.equals(expect));
    eq("scripted size equals helper bytes",
        CompactRegionOps.size(scripted), expect.totalGroupAllocatorBytes());
    eq("scripted groups", carrier(scripted).groupCount(), 1 + script.length);

    // Pinned unsigned policy (CNF.c:367-373,432-437; Block.h:41): the raw Word#
    // pattern normalizes via unsigned add/round/clamp, so high-bit values wrap or clamp
    // exactly like native instead of refusing.
    Object wrapNew = CompactRegionOps.newRegion(-1L);
    ownership("new wrap 2^64-1", wrapNew, 1, 4096L);
    eq("new wrap 2^64-1 auto", carrier(wrapNew).accounting().autoBlockWords(), 512L);
    Object clampNew = CompactRegionOps.newRegion(Long.MIN_VALUE);
    ownership("new clamp 2^63", clampNew, 1, 1032192L);
    eq("new clamp 2^63 auto", carrier(clampNew).accounting().autoBlockWords(), 129024L);
    eq("new clamp max-long", CompactRegionOps.size(CompactRegionOps.newRegion(Long.MAX_VALUE)),
        1032192L);
    Object wrapResize = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(wrapResize, -1L);
    ownership("resize wrap 2^64-1", wrapResize, 2, 8192L);
    Object clampResize = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(clampResize, Long.MIN_VALUE);
    eq("resize clamp 2^63 total", CompactRegionOps.size(clampResize), 1036288L);
    eq("resize clamp 2^63 auto",
        carrier(clampResize).accounting().autoBlockWords(), 129024L);
    Object clampResizeMax = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(clampResizeMax, Long.MAX_VALUE);
    eq("resize clamp max-long total", CompactRegionOps.size(clampResizeMax), 1036288L);

    // Zero-block boundary (native-invalid: CNF.c:171 n_blocks == 0, fatal barf at
    // BlockAlloc.c:526): new refuses signed [-4199, -104], resize refuses [-4119, -24].
    refuses("new zero-block low edge refuses", IllegalStateException.class,
        () -> CompactRegionOps.newRegion(-4199L), "zero-block");
    refuses("new zero-block high edge refuses", IllegalStateException.class,
        () -> CompactRegionOps.newRegion(-104L), "18446744073709551512");
    eq("new below low edge clamps",
        CompactRegionOps.size(CompactRegionOps.newRegion(-4200L)), 1032192L);
    eq("new above high edge wraps small",
        CompactRegionOps.size(CompactRegionOps.newRegion(-103L)), 4096L);
    Object zeroResize = CompactRegionOps.newRegion(0);
    refuses("resize zero-block low edge refuses", IllegalStateException.class,
        () -> CompactRegionOps.resize(zeroResize, -4119L), "zero-block");
    refuses("resize zero-block high edge refuses", IllegalStateException.class,
        () -> CompactRegionOps.resize(zeroResize, -24L), "18446744073709551592");
    eq("failed zero-block resize unchanged", CompactRegionOps.size(zeroResize), 4096L);
    eq("failed zero-block resize groups unchanged", carrier(zeroResize).groupCount(), 1);
    Object belowResize = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(belowResize, -4120L);
    eq("resize below low edge clamps", CompactRegionOps.size(belowResize), 1036288L);
    Object aboveResize = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(aboveResize, -23L);
    eq("resize above high edge wraps small", CompactRegionOps.size(aboveResize), 8192L);

    // Carrier refusal: null and non-carrier inputs refuse loudly, never null, never misread.
    refuses("resize null carrier", IllegalStateException.class,
        () -> CompactRegionOps.resize(null, 0), "non-CompactRegion");
    refuses("resize foreign carrier", IllegalStateException.class,
        () -> CompactRegionOps.resize(new Object(), 0), "non-CompactRegion");
    refuses("size null carrier", IllegalStateException.class,
        () -> CompactRegionOps.size(null), "non-CompactRegion");
    refuses("size foreign carrier", IllegalStateException.class,
        () -> CompactRegionOps.size("compact"), "non-CompactRegion");

    // Deterministic concurrent linearization: every resize appends exactly one group.
    Object shared = CompactRegionOps.newRegion(0);
    int threads = 8;
    int perThread = 25;
    Thread[] workers = new Thread[threads];
    Throwable[] failures = new Throwable[threads];
    for (int t = 0; t < threads; t++) {
      final int slot = t;
      workers[t] = new Thread(() -> {
        try {
          for (int i = 0; i < perThread; i++) {
            CompactRegionOps.resize(shared, 0);
          }
        } catch (Throwable failure) {
          failures[slot] = failure;
        }
      });
      workers[t].start();
    }
    for (Thread worker : workers) {
      worker.join();
    }
    for (Throwable failure : failures) {
      if (failure != null) {
        throw new AssertionError("concurrent resize worker failed", failure);
      }
    }
    long totalGroups = 1L + (long) threads * perThread;
    eq("concurrent groups", carrier(shared).groupCount(), totalGroups);
    eq("concurrent size", CompactRegionOps.size(shared), totalGroups * 4096L);
    eq("concurrent owned bytes", carrier(shared).ownedBytes(), totalGroups * 4096L);

    System.out.println("ok CompactRegionCheck " + checks);
  }
}
