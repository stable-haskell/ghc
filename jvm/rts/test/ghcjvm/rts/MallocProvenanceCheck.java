// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Interior-pointer provenance for foreign {@code ADDRESS} results (Goal 0005
 * WT-FIX-RTS-NOFIB, {@code reverse-complement}).
 *
 * <p>A foreign downcall such as {@code memchr} takes a {@code NATIVE} Addr
 * backed by a {@code NativeSegment} and may return an interior pointer
 * ({@code base + offset}, {@code offset > 0}). The result must share the
 * originating segment owner so a later {@code minusAddr#} stays same-owner;
 * a fresh {@code borrowExternal} owner at the interior address would make
 * every such subtraction refuse across distinct owners. Genuinely unrelated
 * allocations keep distinct owners and still refuse (INV-TEST-003).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.MallocProvenanceCheck}. Also driven by
 * {@link SelfCheck}.
 */
@SuppressWarnings("restricted")
public final class MallocProvenanceCheck {
  private MallocProvenanceCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /**
   * Runs every section; returns the failure count. Callable from {@link SelfCheck}.
   *
   * <p>Flag hygiene: the libc-allocator sections free through the
   * {@code allowUserFfi} libc-free leg, so the flag is set for the run and
   * the previous value restored afterwards.
   */
  public static int run() {
    FAILURES.clear();
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      sections();
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
    return FAILURES.size();
  }

  private static void sections() {
    try {
      memchrInteriorSharesOwner();
    } catch (Throwable t) {
      check("provenance-interior-ran", false, t.toString());
    }
    try {
      memchrFromOffsetSharesOwner();
    } catch (Throwable t) {
      check("provenance-offset-ran", false, t.toString());
    }
    try {
      memchrMissReturnsNull();
    } catch (Throwable t) {
      check("provenance-miss-ran", false, t.toString());
    }
    try {
      distinctOwnersStillRefuse();
    } catch (Throwable t) {
      check("provenance-distinct-ran", false, t.toString());
    }
    try {
      libcMallocInteriorSharesOwner();
    } catch (Throwable t) {
      check("provenance-libcmalloc-ran", false, t.toString());
    }
    try {
      reallocInteriorSharesOwner();
    } catch (Throwable t) {
      check("provenance-realloc-ran", false, t.toString());
    }
    try {
      callocZeroedBounded();
    } catch (Throwable t) {
      check("provenance-calloc-ran", false, t.toString());
    }
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static Addr libcMalloc(long bytes) {
    Object res =
        MallocOps.invokeForeign("malloc", "word64->addr", new Object[] {bytes});
    if (!(res instanceof Addr addr)) {
      throw new AssertionError("libc malloc answered " + res);
    }
    return addr;
  }

  private static void memchrInteriorSharesOwner() {
    Addr p = MallocOps.malloc(64);
    try {
      for (long i = 0; i < 64; i++) {
        p.writeInt8Off(i, (byte) 'A');
      }
      p.writeInt8Off(17, (byte) 'X');
      Object res =
          MallocOps.invokeForeign(
              "memchr", "addr,int32,word64->addr", new Object[] {p, (long) 'X', 64L});
      check("provenance-memchr-is-addr", res instanceof Addr, "got " + res);
      if (!(res instanceof Addr q)) {
        return;
      }
      check("provenance-memchr-same-owner", q.owner == p.owner,
          "distinct owners: q=" + q.owner + " p=" + p.owner);
      long off = q.minus(p);
      check("provenance-memchr-offset", off == 17L, "got " + off);
      check("provenance-memchr-byte", q.readInt8Off(0) == (byte) 'X',
          "got " + q.readInt8Off(0));
    } finally {
      MallocOps.free(p);
    }
  }

  private static void memchrFromOffsetSharesOwner() {
    Addr p = MallocOps.malloc(64);
    try {
      for (long i = 0; i < 64; i++) {
        p.writeInt8Off(i, (byte) 'A');
      }
      p.writeInt8Off(40, (byte) 'Z');
      Addr from = p.plus(5);
      Object res =
          MallocOps.invokeForeign(
              "memchr", "addr,int32,word64->addr", new Object[] {from, (long) 'Z', 59L});
      if (!(res instanceof Addr q)) {
        check("provenance-offset-is-addr", false, "got " + res);
        return;
      }
      check("provenance-offset-same-owner", q.owner == p.owner, "distinct owners");
      check("provenance-offset-vs-base", q.minus(p) == 40L, "got " + q.minus(p));
      check("provenance-offset-vs-from", q.minus(from) == 35L, "got " + q.minus(from));
    } finally {
      MallocOps.free(p);
    }
  }

  private static void memchrMissReturnsNull() {
    Addr p = MallocOps.malloc(16);
    try {
      for (long i = 0; i < 16; i++) {
        p.writeInt8Off(i, (byte) 'A');
      }
      Object res =
          MallocOps.invokeForeign(
              "memchr", "addr,int32,word64->addr", new Object[] {p, (long) 'Q', 16L});
      check("provenance-miss-is-addr", res instanceof Addr, "got " + res);
      if (res instanceof Addr q) {
        check("provenance-miss-is-null", q.profile() == Addr.Profile.PURE && q.token == 0L,
            "profile=" + q.profile() + " token=" + q.token);
      }
    } finally {
      MallocOps.free(p);
    }
  }

  private static void libcMallocInteriorSharesOwner() {
    // A libc malloc buffer is a sized borrow (knownLibcHeapSize), so a
    // foreign interior pointer resolves back to it exactly like an
    // arena-backed malloc.
    Addr p = libcMalloc(128L);
    try {
      for (long i = 0; i < 128; i++) {
        p.writeInt8Off(i, (byte) 'B');
      }
      p.writeInt8Off(100, (byte) 'Y');
      Object res =
          MallocOps.invokeForeign(
              "memchr", "addr,int32,word64->addr", new Object[] {p, (long) 'Y', 128L});
      if (!(res instanceof Addr q)) {
        check("provenance-libcmalloc-is-addr", false, "got " + res);
        return;
      }
      check("provenance-libcmalloc-same-owner", q.owner == p.owner, "distinct owners");
      check("provenance-libcmalloc-offset", q.minus(p) == 100L, "got " + q.minus(p));
    } finally {
      MallocOps.free(p);
    }
  }

  private static void reallocInteriorSharesOwner() {
    // reverse-complement grows its buffer with reallocBytes: the resized
    // libc buffer must stay a sized borrow so memchr into it keeps the
    // owner and the later minusPtr stays same-owner.
    Addr old = libcMalloc(64L);
    for (long i = 0; i < 64; i++) {
      old.writeInt8Off(i, (byte) 'B');
    }
    old.writeInt8Off(60, (byte) 'Z');
    Object grown;
    try {
      grown =
          MallocOps.invokeForeign(
              "realloc", "addr,word64->addr", new Object[] {old, 256L});
    } catch (RuntimeException t) {
      MallocOps.free(old);
      throw t;
    }
    if (!(grown instanceof Addr)) {
      MallocOps.free(old);
      check("provenance-realloc-is-addr", false, "got " + grown);
      return;
    }
    // The old pointer was consumed by realloc: free only the resized owner.
    Addr p = (Addr) grown;
    try {
      check("provenance-realloc-preserves", p.readInt8Off(60) == (byte) 'Z',
          "got " + p.readInt8Off(60));
      Object res =
          MallocOps.invokeForeign(
              "memchr", "addr,int32,word64->addr", new Object[] {p, (long) 'Z', 256L});
      if (!(res instanceof Addr q)) {
        check("provenance-realloc-memchr-is-addr", false, "got " + res);
        return;
      }
      check("provenance-realloc-same-owner", q.owner == p.owner, "distinct owners");
      check("provenance-realloc-offset", q.minus(p) == 60L, "got " + q.minus(p));
    } finally {
      MallocOps.free(p);
    }
  }

  private static void callocZeroedBounded() {
    Object res =
        MallocOps.invokeForeign("calloc", "word64,word64->addr", new Object[] {16L, 8L});
    if (!(res instanceof Addr p)) {
      check("provenance-calloc-is-addr", false, "got " + res);
      return;
    }
    try {
      check("provenance-calloc-zeroed", p.readInt8Off(0) == (byte) 0
          && p.readInt8Off(127) == (byte) 0, "not zeroed");
      Object miss =
          MallocOps.invokeForeign(
              "memchr", "addr,int32,word64->addr", new Object[] {p, (long) 'Q', 128L});
      check("provenance-calloc-miss-is-null",
          miss instanceof Addr q && q.profile() == Addr.Profile.PURE && q.token == 0L,
          "got " + miss);
    } finally {
      MallocOps.free(p);
    }
  }

  private static void distinctOwnersStillRefuse() {
    Addr a = MallocOps.malloc(16);
    Addr b = MallocOps.malloc(16);
    try {
      boolean threw = false;
      String message = null;
      try {
        a.minus(b);
      } catch (IllegalStateException e) {
        threw = true;
        message = e.getMessage();
      }
      check("provenance-distinct-refuses", threw, "no refusal");
      check("provenance-distinct-message",
          message != null && message.contains("across distinct NativeSegment owners"),
          "got " + message);
    } finally {
      MallocOps.free(a);
      MallocOps.free(b);
    }
  }
}
