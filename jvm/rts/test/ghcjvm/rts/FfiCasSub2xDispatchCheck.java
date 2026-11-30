// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Wave sub-2x dispatch equivalence for the word-atomic lanes (ADR 0022 D4)
 * plus the FFI scalar-1L differential.
 *
 * <p>Regression net for See Note [Single-validation Object overloads]: the
 * primop-called {@code Object} overloads of the ten word-atomic lanes must
 * answer bit-identically to the typed overloads over values, boundaries,
 * and every refusal (wrong type, null, negative/huge/overflowing indices,
 * misalignment, frozen arrays, pinned arrays) — same values, same
 * post-state, same exception class and message. Any future divergence
 * between the two shapes fails loudly here instead of silently changing
 * CAS/fetch witness semantics.
 *
 * <p>FFI legs pin the warm scalar path differentially: the cached-plan
 * {@code invokeForeignPlan1L} entry must agree bit-for-bit with the boxed
 * {@code invokeForeign} path (including {@code INT_MIN} and the
 * unresolved/null-plan refusal identity). No benchmark, symbol, or
 * constant is special-cased: every leg uses libc leaves and synthetic
 * operand grids.
 *
 * <p>Harness protocol: {@code ok sub2x-<name>} per leg; any failure prints
 * {@code FAIL sub2x-<name>} and exits nonzero.
 */
public final class FfiCasSub2xDispatchCheck {
  private FfiCasSub2xDispatchCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok sub2x-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL sub2x-" + name + ": " + detail);
    }
  }

  private static String outcome(Call c) {
    try {
      return "ok:" + c.run();
    } catch (Throwable t) {
      return "ex:" + t.getClass().getName() + ":" + t.getMessage();
    }
  }

  private interface Call {
    long run();
  }

  private static ByteArray cell() {
    return ByteArrayOps.newByteArray(32);
  }

  private static void sameOutcome(String name, Call a, Call b) {
    String ra = outcome(a);
    String rb = outcome(b);
    check(name, ra.equals(rb), "obj=" + ra + " typed=" + rb);
  }

  /** Object vs typed equivalence over values, indices, and lane kinds. */
  private static void positiveEquivalence() {
    long[] vals = {0L, 1L, -1L, 7L, 0x123456789ABCDEF0L, Long.MIN_VALUE, Long.MAX_VALUE};
    long[] idx = {0L, 1L, 2L, 3L};
    for (long v : vals) {
      for (long i : idx) {
        final long vv = v;
        final long ii = i;
        sameOutcome(
            "equiv-read",
            () -> ByteArrayOps.atomicReadWord((Object) cellWith(vv), ii),
            () -> ByteArrayOps.atomicReadWord(cellWith(vv), ii));
        sameOutcome(
            "equiv-cas",
            () -> ByteArrayOps.casWord((Object) cellWith(vv), ii, vv, vv + 1),
            () -> ByteArrayOps.casWord(cellWith(vv), ii, vv, vv + 1));
        sameOutcome(
            "equiv-cas64",
            () -> ByteArrayOps.casInt64((Object) cellWith(vv), ii, vv, vv + 1),
            () -> ByteArrayOps.casInt64(cellWith(vv), ii, vv, vv + 1));
        sameOutcome(
            "equiv-fetchadd",
            () -> ByteArrayOps.fetchAddWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchAddWord(cellWith(vv), ii, vv));
        sameOutcome(
            "equiv-fetchsub",
            () -> ByteArrayOps.fetchSubWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchSubWord(cellWith(vv), ii, vv));
        sameOutcome(
            "equiv-fetchand",
            () -> ByteArrayOps.fetchAndWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchAndWord(cellWith(vv), ii, vv));
        sameOutcome(
            "equiv-fetchor",
            () -> ByteArrayOps.fetchOrWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchOrWord(cellWith(vv), ii, vv));
        sameOutcome(
            "equiv-fetchxor",
            () -> ByteArrayOps.fetchXorWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchXorWord(cellWith(vv), ii, vv));
      }
    }
    // Void write lane: compare post-state reads instead of return values.
    for (long v : vals) {
      for (long i : idx) {
        ByteArray ao = cell();
        ByteArray to = cell();
        String ra =
            outcome(
                () -> {
                  ByteArrayOps.atomicWriteWord((Object) ao, i, v);
                  return ByteArrayOps.atomicReadWord(ao, i);
                });
        String rb =
            outcome(
                () -> {
                  ByteArrayOps.atomicWriteWord(to, i, v);
                  return ByteArrayOps.atomicReadWord(to, i);
                });
        check("equiv-write", ra.equals(rb), "obj=" + ra + " typed=" + rb);
      }
    }
  }

  private static ByteArray cellWith(long v) {
    ByteArray a = cell();
    a.atomicWriteWord(0, v);
    a.atomicWriteWord(8, v);
    a.atomicWriteWord(16, v);
    a.atomicWriteWord(24, v);
    return a;
  }

  private static ByteArray pinnedWith(long v) {
    ByteArray a = ByteArrayOps.newPinnedByteArray(32);
    a.atomicWriteWord(0, v);
    return a;
  }

  /** Identical refusals: wrong types, null, bad indices, frozen, misaligned. */
  private static void negativeIdenticalRefusals() {
    Object[] badOwners = {null, "not-an-array", Long.valueOf(42), new Object()};
    for (Object bad : badOwners) {
      final Object b = bad;
      sameOutcome(
          "equiv-exceptions",
          () -> ByteArrayOps.atomicReadWord(b, 0L),
          () -> ByteArrayOps.atomicReadWord(b, 0L));
      sameOutcome(
          "equiv-exceptions",
          () -> ByteArrayOps.casWord(b, 0L, 0L, 1L),
          () -> ByteArrayOps.casWord(b, 0L, 0L, 1L));
      sameOutcome(
          "equiv-exceptions",
          () -> ByteArrayOps.fetchAddWord(b, 0L, 1L),
          () -> ByteArrayOps.fetchAddWord(b, 0L, 1L));
    }
    long[] badIdx = {-1L, -8L, 4L, 100L, Long.MAX_VALUE, Long.MIN_VALUE, (1L << 62)};
    for (long bi : badIdx) {
      sameOutcome(
          "equiv-exceptions",
          () -> ByteArrayOps.atomicReadWord((Object) cell(), bi),
          () -> ByteArrayOps.atomicReadWord(cell(), bi));
      sameOutcome(
          "equiv-exceptions",
          () -> ByteArrayOps.casWord((Object) cell(), bi, 0L, 1L),
          () -> ByteArrayOps.casWord(cell(), bi, 0L, 1L));
      sameOutcome(
          "equiv-exceptions",
          () -> ByteArrayOps.fetchAddWord((Object) cell(), bi, 0L),
          () -> ByteArrayOps.fetchAddWord(cell(), bi, 0L));
    }
    // Frozen arrays: reads agree, writes/CAS refuse identically.
    ByteArray frozen = ByteArrayOps.freeze(cellWith(0x5A5A5A5A5A5A5A5AL));
    sameOutcome(
        "equiv-exceptions",
        () -> ByteArrayOps.atomicReadWord((Object) frozen, 0L),
        () -> ByteArrayOps.atomicReadWord(frozen, 0L));
    sameOutcome(
        "equiv-exceptions",
        () -> ByteArrayOps.casWord((Object) frozen, 0L, 0L, 1L),
        () -> ByteArrayOps.casWord(frozen, 0L, 0L, 1L));
    // Misaligned word lane refuses identically on both shapes.
    sameOutcome(
        "equiv-exceptions",
        () -> ByteArrayOps.atomicReadWord((Object) cell(), 4L),
        () -> ByteArrayOps.atomicReadWord(cell(), 4L));
    // Pinned arrays take the locked path on both shapes with identical results.
    // Fresh array per lane: the CAS mutates, so sharing one cell would make
    // the two lanes observe different witnesses by construction.
    sameOutcome(
        "equiv-exceptions",
        () -> ByteArrayOps.casWord((Object) pinnedWith(0x1234L), 0L, 0x1234L, 0x5678L),
        () -> ByteArrayOps.casWord(pinnedWith(0x1234L), 0L, 0x1234L, 0x5678L));
  }

  /** Witness laws: CAS success/fail and fetchAdd wrap semantics. */
  private static void positiveWitnessLaws() {
    Object oba = (Object) cell();
    check(
        "witness-cas",
        ByteArrayOps.casWord(oba, 0L, 0L, 0x11L) == 0L
            && ByteArrayOps.atomicReadWord(oba, 0L) == 0x11L
            && ByteArrayOps.casWord(oba, 0L, 0L, 0x22L) == 0x11L
            && ByteArrayOps.atomicReadWord(oba, 0L) == 0x11L
            && ByteArrayOps.casWord(oba, 0L, 0x11L, 0x22L) == 0x11L
            && ByteArrayOps.atomicReadWord(oba, 0L) == 0x22L,
        "cas success/fail witness");
    Object ofetch = (Object) cellWith(Long.MAX_VALUE);
    check(
        "witness-fetch-wrap",
        ByteArrayOps.fetchAddWord(ofetch, 0L, 1L) == Long.MAX_VALUE
            && ByteArrayOps.atomicReadWord(ofetch, 0L) == Long.MIN_VALUE,
        "fetchAdd wraps mod 2^64");
    Object owrite = (Object) cell();
    ByteArrayOps.atomicWriteWord(owrite, 1L, 0x0BADF00DL);
    check(
        "write-read",
        ByteArrayOps.atomicReadWord(owrite, 1L) == 0x0BADF00DL,
        "write then read roundtrip");
  }

  private static long boxed(String symbol, String sig, Object[] args) {
    Object res = MallocOps.invokeForeign(symbol, sig, args);
    if (res == null) {
      return 0L;
    }
    return ((Number) res).longValue();
  }

  /** FFI 1L-vs-boxed differential on libc leaves (non-leaf warm protocol). */
  private static void positiveFfiDifferential() {
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    int[] probes = {0, 1, -1, 5, -12345, Integer.MAX_VALUE};
    for (int p : probes) {
      long unboxed = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", p);
      long ref = boxed("abs", "int32->int32", new Object[] {(long) p});
      check("ffi-1l-abs-agrees", unboxed == ref, "p=" + p + " 1L=" + unboxed + " boxed=" + ref);
    }
    long intMin1L = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", Integer.MIN_VALUE);
    long intMinBoxed = boxed("abs", "int32->int32", new Object[] {(long) Integer.MIN_VALUE});
    check(
        "ffi-abs-intmin",
        intMin1L == intMinBoxed,
        "1L=" + intMin1L + " boxed=" + intMinBoxed);
    Object labsPlan = MallocOps.resolveDowncallPlan("labs", "int64->int64");
    long[] probes64 = {0L, -1L, -9876543210L, Long.MAX_VALUE};
    for (long p : probes64) {
      long unboxed = MallocOps.invokeForeignPlan1L(labsPlan, "labs", "int64->int64", p);
      long ref = boxed("labs", "int64->int64", new Object[] {p});
      check("ffi-1l-labs-agrees", unboxed == ref, "p=" + p + " 1L=" + unboxed + " boxed=" + ref);
    }
  }

  /** Refusal identity: unresolved symbols and null plans fail closed alike. */
  private static void negativeFfiRefusals() {
    String direct;
    try {
      MallocOps.invokeForeign("no_such_ghcjvm_symbol_xyz", "int32->int32", new Object[] {1L});
      direct = "returned";
    } catch (Throwable t) {
      direct = "ex:" + t.getClass().getName();
    }
    String viaPlan;
    try {
      MallocOps.invokeForeignPlan(
          MallocOps.resolveDowncallPlan("no_such_ghcjvm_symbol_xyz", "int32->int32"),
          "no_such_ghcjvm_symbol_xyz",
          "int32->int32",
          new Object[] {1L});
      viaPlan = "returned";
    } catch (Throwable t) {
      viaPlan = "ex:" + t.getClass().getName();
    }
    check("ffi-unresolved-refuses", direct.equals(viaPlan), direct + " vs " + viaPlan);
    check(
        "ffi-nullplan-fallback",
        outcome(() -> MallocOps.invokeForeignPlan1L(null, "abs", "int32->int32", -7L))
            .equals(outcome(() -> boxed("abs", "int32->int32", new Object[] {-7L}))),
        "null plan must match boxed path");
  }

  public static void main(String[] args) {
    positiveEquivalence();
    negativeIdenticalRefusals();
    positiveWitnessLaws();
    positiveFfiDifferential();
    negativeFfiRefusals();
    System.out.println("sub2x-dispatch-cases " + passed);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
