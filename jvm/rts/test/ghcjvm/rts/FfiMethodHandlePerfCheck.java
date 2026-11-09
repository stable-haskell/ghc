// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * WT-1B: correctness of the {@link MallocOps#invokeForeign} downcall fast
 * path on real C functions: the pre-computed {@code spreaderMh} exact
 * spreader plus the allocation-free primitive-argument path.
 *
 * <p>Every check goes through the single boxed {@link
 * MallocOps#invokeForeign} entry point, so unsigned conversions,
 * borrow/lease checks, libc-heap owner wrapping, errno capture, and the
 * {@code spreaderMh} fast path are all exercised exactly as production
 * calls exercise them. Also carries regression checks for every {@code
 * gpt-6-astra} review finding: unsigned {@code word32} results, zero-arg
 * {@code <dynamic>} calls, static {@code Addr} arguments, {@code
 * __hscore_open} variadic classification, two-argument {@code calloc},
 * and {@code free} borrow/lease refusals.
 *
 * <p>Output contract (enforced by tests/e2e/test_runtime.py via SelfCheck):
 * every line printed by {@link #run} starts with {@code ok } on success.
 * A failure prints {@code FAIL ...} and {@link #run} returns nonzero, so
 * SelfCheck exits 1; the benchmark timing is likewise an {@code ok
 * ffimh-perf ...} line, never a bare timing line.
 */
public final class FfiMethodHandlePerfCheck {
  private FfiMethodHandlePerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println(
        (ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void expectRefused(String name, Runnable action) {
    try {
      action.run();
    } catch (IllegalStateException e) {
      check(
          name,
          e.getMessage() != null && e.getMessage().contains("REFUSED"),
          "wrong refusal: " + e);
      return;
    } catch (Throwable t) {
      check(name, false, "wrong exception: " + t);
      return;
    }
    check(name, false, "did not refuse");
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    FAILURES.clear();
    try {
      boxedRealFunctions();
    } catch (Throwable t) {
      check("ffimh-boxed-ran", false, t.toString());
    }
    try {
      unsignedWord32();
    } catch (Throwable t) {
      check("ffimh-word32-ran", false, t.toString());
    }
    try {
      staticAddrStrlen();
    } catch (Throwable t) {
      check("ffimh-static-ran", false, t.toString());
    }
    try {
      zeroArgDynamic();
    } catch (Throwable t) {
      check("ffimh-dynamic-ran", false, t.toString());
    }
    try {
      hscoreOpenVariadic();
    } catch (Throwable t) {
      check("ffimh-open-ran", false, t.toString());
    }
    try {
      callocTwoArgs();
    } catch (Throwable t) {
      check("ffimh-calloc-ran", false, t.toString());
    }
    try {
      mallocFreeBorrowLease();
    } catch (Throwable t) {
      check("ffimh-malloc-ran", false, t.toString());
    }
    try {
      reallocAndBzero();
    } catch (Throwable t) {
      check("ffimh-realloc-ran", false, t.toString());
    }
    try {
      realpathBoxed();
    } catch (Throwable t) {
      check("ffimh-realpath-ran", false, t.toString());
    }
    try {
      errnoStillCaptured();
    } catch (Throwable t) {
      check("ffimh-errno-ran", false, t.toString());
    }
    try {
      benchmark();
    } catch (Throwable t) {
      check("ffimh-perf-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- helpers

  private static Addr cString(String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    return Addr.nativeAddr(seg, 0);
  }

  private static NativeSegment ownerOf(Addr a) {
    if (a.owner instanceof NativeSegment seg) {
      return seg;
    }
    throw new IllegalStateException("expected NativeSegment owner, got " + a.owner);
  }

  private static String allowUserFfi(String value) {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    if (value == null) {
      System.clearProperty("ghcjvm.allowUserFfi");
    } else {
      System.setProperty("ghcjvm.allowUserFfi", value);
    }
    return prev;
  }

  private static void restoreUserFfi(String prev) {
    if (prev == null) {
      System.clearProperty("ghcjvm.allowUserFfi");
    } else {
      System.setProperty("ghcjvm.allowUserFfi", prev);
    }
  }

  // ---------------------------------------------------------- boxed path on real C

  private static void boxedRealFunctions() {
    Addr hello = cString("hello");
    try {
      Object len =
          MallocOps.invokeForeign("strlen", "addr->word64", new Object[] {hello});
      check("ffimh-boxed-strlen",
          len instanceof Number n && n.longValue() == 5L, "got " + len);
      Object neg =
          MallocOps.invokeForeign("abs", "int32->int32", new Object[] {-12345L});
      check("ffimh-boxed-abs",
          neg instanceof Number n && n.longValue() == 12345L, "got " + neg);
      Object pid = MallocOps.invokeForeign("getpid", "->int32", new Object[0]);
      check("ffimh-boxed-getpid",
          pid instanceof Number n && n.longValue() > 0L, "got " + pid);
      Addr ab = cString("abc");
      Addr abd = cString("abd");
      try {
        Object eq =
            MallocOps.invokeForeign(
                "memcmp", "addr,addr,word64->int32", new Object[] {ab, ab, 3L});
        check("ffimh-boxed-memcmp-eq",
            eq instanceof Number n && n.longValue() == 0L, "got " + eq);
        Object lt =
            MallocOps.invokeForeign(
                "memcmp", "addr,addr,word64->int32", new Object[] {ab, abd, 3L});
        check("ffimh-boxed-memcmp-lt",
            lt instanceof Number n && n.longValue() < 0L, "got " + lt);
      } finally {
        ownerOf(ab).close();
        ownerOf(abd).close();
      }
    } finally {
      ownerOf(hello).close();
    }
  }

  // ---------------------------------------------------------- review regressions

  private static void unsignedWord32() {
    // gpt-6-astra: an unsigned word32 result must widen, never sign-extend.
    Object max =
        MallocOps.invokeForeign("htonl", "word32->word32", new Object[] {0xffffffffL});
    check("ffimh-word32-max",
        max instanceof Number n && n.longValue() == 4294967295L, "got " + max);
    Object swapped =
        MallocOps.invokeForeign("htonl", "word32->word32", new Object[] {0x01020304L});
    check("ffimh-word32-swap",
        swapped instanceof Number n && n.longValue() == 0x04030201L, "got " + swapped);
  }

  private static void staticAddrStrlen() {
    // gpt-6-astra: a static Addr argument keeps its lifetime roots through
    // the downcall instead of dropping them.
    Addr hello = Addr.staticBytes("hello\0".getBytes(StandardCharsets.UTF_8));
    Object len =
        MallocOps.invokeForeign("strlen", "addr->word64", new Object[] {hello});
    check("ffimh-static-strlen",
        len instanceof Number n && n.longValue() == 5L, "got " + len);
  }

  private static void zeroArgDynamic() {
    // gpt-6-astra: a <dynamic> call with zero fixed args (startIdx=1,
    // arity=0) must size no array by arity-1.
    Object boxedPid = MallocOps.invokeForeign("getpid", "->int32", new Object[0]);
    Addr fn = MallocOps.resolveLabel("getpid");
    check("ffimh-dynamic-resolved", fn != null, "null");
    Object dynPid =
        MallocOps.invokeForeign("<dynamic>", "addr->int32", new Object[] {fn});
    check("ffimh-dynamic-getpid",
        dynPid instanceof Number n && n.longValue() > 0L, "got " + dynPid);
    check(
        "ffimh-dynamic-matches-boxed",
        boxedPid instanceof Number b
            && dynPid instanceof Number d
            && b.longValue() == d.longValue(),
        "boxed=" + boxedPid + " dynamic=" + dynPid);
    // A zero-argument wrapper stub allocates with an empty descriptor.
    // The adjustor owns the stable pointer once created: freeing the stub
    // releases it, so the explicit free below only runs when creation
    // itself failed.
    StableTable.StablePtr hptr = StableTable.RUNTIME.mkPtr(new Object());
    Addr typeAddr = cString("l");
    boolean hptrLive = true;
    try {
      Object stub =
          MallocOps.invokeForeign(
              "createAdjustor", "addr,addr,addr->addr", new Object[] {hptr, 0L, typeAddr});
      check("ffimh-adjustor-zero-created", stub instanceof Addr, "got " + stub);
      if (stub instanceof Addr stubAddr) {
        Object freed =
            MallocOps.invokeForeign(
                "freeHaskellFunctionPtr", "addr->void", new Object[] {stubAddr});
        check("ffimh-adjustor-zero-freed", freed == null, "got " + freed);
        hptrLive = false;
      }
    } finally {
      ownerOf(typeAddr).close();
      if (hptrLive) {
        try {
          StableTable.RUNTIME.free(hptr.id);
        } catch (RuntimeException ignored) {
        }
      }
    }
  }

  /** ENOENT on Linux and Darwin. */
  private static final int ENOENT = 2;

  private static final String MISSING = "/ghcjvm-ffi-mh-missing/x";

  private static void hscoreOpenVariadic() {
    // gpt-6-astra: __hscore_open must rename to open before variadic
    // classification, so its 3-arg shape matches open exactly.
    Addr missing = cString(MISSING);
    try {
      Object rc =
          MallocOps.invokeForeign(
              "__hscore_open", "addr,int32,int32->int32",
              new Object[] {missing, 0L, 0L});
      check("ffimh-hscore-open-rc",
          rc instanceof Number n && n.longValue() == -1L, "rc=" + rc);
      check("ffimh-hscore-open-errno",
          DeviceErrno.get() == ENOENT, "errno=" + DeviceErrno.get());
      DeviceErrno.set(0);
      Object rc2 =
          MallocOps.invokeForeign(
              "open", "addr,int32,int32->int32", new Object[] {missing, 0L, 0L});
      check("ffimh-open-rc",
          rc2 instanceof Number n && n.longValue() == -1L, "rc=" + rc2);
      check("ffimh-open-errno",
          DeviceErrno.get() == ENOENT, "errno=" + DeviceErrno.get());
      DeviceErrno.set(0);
    } finally {
      ownerOf(missing).close();
    }
  }

  private static void callocTwoArgs() {
    // gpt-6-astra: libc calloc takes two arguments (count, size).
    String prev = allowUserFfi("true");
    try {
      Object out =
          MallocOps.invokeForeign("calloc", "word64,word64->addr", new Object[] {4L, 16L});
      check("ffimh-calloc-nonnull", out instanceof Addr, "got " + out);
      if (out instanceof Addr a && a.owner instanceof NativeSegment seg) {
        check("ffimh-calloc-libc", seg.isLibcHeapBorrow(), "not a libc borrow");
        boolean zeroed = true;
        for (int i = 0; i < 64; i++) {
          zeroed &= seg.getByte(i) == 0;
        }
        check("ffimh-calloc-zeroed", zeroed, "calloc memory not zeroed");
        MallocOps.free(a);
        check("ffimh-calloc-free", seg.isClosed(), "free did not close");
      }
    } finally {
      restoreUserFfi(prev);
    }
  }

  // ---------------------------------------------------------- malloc/free/lease/realpath

  private static void mallocFreeBorrowLease() {
    // gpt-6-astra (D-069): freeing an external borrow keeps the owner's
    // loud refusal instead of handing the address to libc free.
    String cleared = allowUserFfi(null);
    try {
      NativeSegment ext =
          NativeSegment.borrowExternal(java.lang.foreign.MemorySegment.ofAddress(0x10000L));
      expectRefused("ffimh-free-borrow-refused", () -> MallocOps.free(ext.addr(0)));
    } finally {
      restoreUserFfi(cleared);
    }
    // malloc/free through the boxed path, plus D-124 under a lease.
    String prev = allowUserFfi("true");
    try {
      Object out = MallocOps.invokeForeign("malloc", "word64->addr", new Object[] {8L});
      check("ffimh-malloc-boxed-addr", out instanceof Addr, "got " + out);
      if (out instanceof Addr a && a.owner instanceof NativeSegment libc) {
        check("ffimh-malloc-boxed-libc", libc.isLibcHeapBorrow(), "not a libc borrow");
        MallocOps.free(a);
        check("ffimh-malloc-boxed-free", libc.isClosed(), "free did not close");
        MallocOps.free(a);
        check("ffimh-malloc-boxed-double-noop", true, null);
      }
      Object out2 = MallocOps.invokeForeign("malloc", "word64->addr", new Object[] {32L});
      if (out2 instanceof Addr a2 && a2.owner instanceof NativeSegment seg2) {
        // D-124: freeing a libc-heap borrow while a NativeOpLease is
        // active refuses instead of freeing under the lease.
        NativeOpLease lease = NativeOpLease.acquireSpan(a2, 32L);
        boolean leaseThrew = false;
        try {
          MallocOps.free(a2);
        } catch (IllegalStateException e) {
          leaseThrew =
              e.getMessage() != null && e.getMessage().contains("NativeOpLease");
        } finally {
          lease.release();
        }
        check("ffimh-lease-refused", leaseThrew, "free under an active lease did not refuse");
        check("ffimh-lease-still-open", !seg2.isClosed(), "refused free closed the segment");
        MallocOps.free(a2);
        check("ffimh-lease-free-after-release", seg2.isClosed(), "free after release failed");
      } else {
        check("ffimh-lease-addr", false, "malloc did not return native Addr: " + out2);
      }
    } finally {
      restoreUserFfi(prev);
    }
  }

  private static void reallocAndBzero() {
    String prev = allowUserFfi("true");
    try {
      Object grown =
          MallocOps.invokeForeign(
              "realloc", "addr,word64->addr", new Object[] {Addr.nullAddr(), 24L});
      check("ffimh-realloc-nonnull", grown instanceof Addr, "got " + grown);
      if (grown instanceof Addr g && g.owner instanceof NativeSegment gseg) {
        check("ffimh-realloc-libc", gseg.isLibcHeapBorrow(), "not a libc borrow");
        MallocOps.free(g);
        check("ffimh-realloc-free", gseg.isClosed(), "free did not close");
      }
      NativeSegment zseg = new NativeSegment(16);
      try {
        for (int i = 0; i < 16; i++) {
          zseg.setByte(i, (byte) (i + 1));
        }
        Object rc =
            MallocOps.invokeForeign(
                "bzero", "addr,word64->void", new Object[] {zseg.addr(0), 16L});
        check("ffimh-bzero-void", rc == null, "got " + rc);
        boolean zeroed = true;
        for (int i = 0; i < 16; i++) {
          zeroed &= zseg.getByte(i) == 0;
        }
        check("ffimh-bzero-cleared", zeroed, "bzero did not clear");
      } finally {
        zseg.close();
      }
    } finally {
      restoreUserFfi(prev);
    }
  }

  private static void realpathBoxed() {
    String prev = allowUserFfi("true");
    NativeSegment pathSeg = new NativeSegment(8);
    NativeSegment bufSeg = new NativeSegment(4096);
    try {
      pathSeg.setByte(0, (byte) '/');
      pathSeg.setByte(1, (byte) 0);
      Addr pathAddr = pathSeg.addr(0);
      Addr bufAddr = bufSeg.addr(0);
      Object out =
          MallocOps.invokeForeign(
              "realpath", "addr,addr->addr", new Object[] {pathAddr, bufAddr});
      check(
          "ffimh-realpath-boxed-shares",
          out instanceof Addr a && a.owner == bufSeg,
          "got " + out);
      Object heap =
          MallocOps.invokeForeign(
              "realpath", "addr,addr->addr", new Object[] {pathAddr, Addr.nullAddr()});
      check(
          "ffimh-realpath-boxed-libc",
          heap instanceof Addr ha
              && ha.owner instanceof NativeSegment hs
              && hs.isLibcHeapBorrow(),
          "got " + heap);
      if (heap instanceof Addr ha2 && ha2.owner instanceof NativeSegment heapSeg) {
        MallocOps.free(ha2);
        check("ffimh-realpath-boxed-free", heapSeg.isClosed(), "not freed");
      }
    } finally {
      pathSeg.close();
      bufSeg.close();
      restoreUserFfi(prev);
    }
  }

  // ---------------------------------------------------------- errno still captured

  private static void errnoStillCaptured() {
    Addr missing = cString(MISSING);
    try {
      DeviceErrno.set(DeviceErrno.EIO);
      Object rc =
          MallocOps.invokeForeign(
              "open", "addr,int32->int32", new Object[] {missing, 0});
      check("ffimh-errno-rc",
          rc instanceof Number n && n.longValue() == -1L, "got " + rc);
      check("ffimh-errno-captured", DeviceErrno.get() == 2, "errno=" + DeviceErrno.get());
      DeviceErrno.set(0);
    } finally {
      ownerOf(missing).close();
    }
  }

  // ---------------------------------------------------------- 100k downcalls

  private static void benchmark() {
    for (int i = 0; i < 20_000; i++) {
      MallocOps.invokeForeign("abs", "int32->int32", new Object[] {-12345L});
    }
    long sink = 0L;
    long start = System.nanoTime();
    for (int i = 0; i < 100_000; i++) {
      Object v = MallocOps.invokeForeign("abs", "int32->int32", new Object[] {-12345L});
      sink += ((Number) v).longValue();
    }
    long ns = System.nanoTime() - start;
    check("ffimh-perf-correct", sink == 100_000L * 12345L, "sink=" + sink);
    // gpt-6-astra P2: the timing rides an "ok "-prefixed line, never a bare one.
    System.out.println("ok ffimh-perf ns/op=" + ns / 100_000L + " calls=100000");
  }
}
