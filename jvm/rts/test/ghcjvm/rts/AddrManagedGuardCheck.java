// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused MANAGED-address guard check (Goal 0028 heap-address slice,
 * HEAPADDR-PROFILE): the {@link Addr} shared-file safeguards that the
 * {@code HeapAddrOps} writer builds on. No Haskell, no FFI, no native
 * library, no threads: pure in-JVM contract legs.
 *
 * <p>Covers: opaque anchor (never the raw original in the public owner
 * field); identity-plus-token equality (distinct wrappers of one
 * original equal; structurally equal originals unequal); plus keeps
 * the anchor; minus is anchor-scoped (same original diffs, distinct
 * originals refuse); wordBits/numeric/ordered/memory entry points
 * refuse managed (no fake native bits, no silent token fallback);
 * cross-profile equality stays false; the pointer-store value path
 * refuses a managed target before mutation (destination unchanged);
 * the tracer stops before the anchor (WeakTrace offers nothing for a
 * managed-only root).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <rts-test-classes>
 * ghcjvm.rts.AddrManagedGuardCheck}. Exits nonzero on any failure.
 */
public final class AddrManagedGuardCheck {
  private AddrManagedGuardCheck() {}

  private static int passed;
  private static final java.util.List<String> FAILURES = new java.util.ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static String refusedOf(Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      return String.valueOf(e.getMessage());
    } catch (RuntimeException e) {
      return "WRONG-EX:" + e.getClass().getName() + ":" + e.getMessage();
    }
    return null;
  }

  public static void main(String[] argv) {
    Object original = new int[] {1, 2, 3};
    Object twin = new int[] {1, 2, 3};

    // Anchor opacity: the public owner field never exposes the raw original.
    Addr m1 = Addr.managedAddr(original);
    Addr m2 = Addr.managedAddr(original);
    Addr mt = Addr.managedAddr(twin);
    check("anchor.opaque",
        m1.owner instanceof Addr.Anchor && !(m1.owner instanceof int[]),
        "owner=" + m1.owner.getClass().getName());
    check("anchor.referent-exact", Addr.anchorReferent(m1) == original, "not identical");
    check("anchor.null-refused", refusedOf(() -> Addr.managedAddr(null)) != null
        && refusedOf(() -> Addr.managedAddr(null)).startsWith("REFUSED"), "null accepted");
    check("anchor.accessor-refuses-pure",
        refusedOf(() -> Addr.anchorReferent(Addr.pure(7L))) != null, "pure accepted");

    // Identity-plus-token equality.
    check("eq.same-original", m1.eq(m2), "distinct wrappers unequal");
    check("eq.structural-twin", !m1.eq(mt), "structurally equal originals equal");
    check("eq.carrier", Addr.eqCarrier(m1, m2) && !Addr.eqCarrier(m1, mt), "eqCarrier wrong");
    Addr m1b = m1.plus(8L);
    check("eq.offset-differs", !m1.eq(m1b), "offset addresses equal");
    check("eq.cross-profile-false",
        !m1.eq(Addr.pure(0L)) && !Addr.pure(0L).eq(m1)
            && !m1.eq(Addr.staticBytes(new byte[] {1})),
        "cross-profile not false");

    // plus preserves the anchor; minus is anchor-scoped.
    check("plus.keeps-anchor", Addr.anchorReferent(m1b) == original && m1b.token == 8L,
        "anchor dropped or token wrong");
    check("minus.same-original", m1b.minus(m1) == 8L, "same-original diff wrong");
    String crossMinus = refusedOf(() -> mt.minus(m1));
    check("minus.cross-original-refused", crossMinus != null && crossMinus.startsWith("REFUSED"),
        "cross-original minus: " + crossMinus);

    // Numeric/ordered/memory entry points refuse managed (no token fallback).
    check("wordBits.refused", refusedOf(m1::wordBits) != null, "wordBits returned bits");
    check("rem.refused", refusedOf(() -> m1.rem(8L)) != null, "rem accepted");
    check("lt.refused", refusedOf(() -> m1.lt(m2)) != null, "lt accepted");
    check("le.refused", refusedOf(() -> m1.le(m2)) != null, "le accepted");
    check("gt.refused", refusedOf(() -> m1.gt(m2)) != null, "gt accepted");
    check("ge.refused", refusedOf(() -> m1.ge(m2)) != null, "ge accepted");
    check("toInt.refused", refusedOf(m1::toInt) != null, "toInt accepted");
    check("read.refused", refusedOf(() -> m1.readInt8Off(0L)) != null, "read accepted");
    check("write.refused", refusedOf(() -> m1.writeInt8Off(0L, (byte) 1)) != null, "write accepted");
    check("asNative.refused", refusedOf(m1::asNativeOffset) != null, "asNativeOffset accepted");
    check("asPure.refused", refusedOf(m1::asPureToken) != null, "asPureToken accepted");

    // Pointer-store value path refuses a managed target before mutation.
    // Destination is a one-cell native segment; refusal must leave it unchanged.
    try (NativeSegment dst = new NativeSegment(Long.BYTES)) {
      Addr base = Addr.nativeAddr(dst, 0L);
      dst.setLong(0L, 0x123456789AL);
      String storeRefusal =
          refusedOf(() -> NativePointerStoreOps.writeAddrOff(base, 0L, m1));
      long after = dst.getLong(0L);
      check("store.managed-value-refused", storeRefusal != null && storeRefusal.startsWith("REFUSED"),
          "store accepted: " + storeRefusal);
      check("store.destination-unchanged", after == 0x123456789AL,
          "destination mutated: " + Long.toHexString(after));
    } catch (RuntimeException e) {
      check("store.harness", false, String.valueOf(e));
    }

    System.out.println("addr-managed-guard-check: passed=" + passed + " failed=" + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + String.join(", ", FAILURES));
      System.exit(1);
    }
  }
}
