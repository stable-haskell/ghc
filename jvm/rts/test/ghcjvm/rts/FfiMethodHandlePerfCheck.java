// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * WT-1B: {@link FfiCallSite} collateral — caching, correctness on real C
 * functions, and the 100k-downcall benchmark.
 *
 * <p>Correctness covers {@code strlen}, {@code abs}, {@code memcmp},
 * {@code malloc}/{@code free}, and {@code realpath} through the boxed
 * {@code invokeForeign} path and the primitive {@code invokeForeignLong*} /
 * {@code invokeForeignVoid*} fast paths, plus a rerun of every
 * {@link RtsTier2AndDefectsCheck} assertion (D-069, D-071, D-077, D-083,
 * D-124, D-125, D-127, D-129, D-130, D-141 and neighbors).
 */
public final class FfiMethodHandlePerfCheck {
  private FfiMethodHandlePerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    FAILURES.clear();
    try {
      siteCacheIdentity();
    } catch (Throwable t) {
      check("ffimh-cache-ran", false, t.toString());
    }
    try {
      specialKinds();
    } catch (Throwable t) {
      check("ffimh-kinds-ran", false, t.toString());
    }
    try {
      boxedRealFunctions();
    } catch (Throwable t) {
      check("ffimh-boxed-ran", false, t.toString());
    }
    try {
      longRealFunctions();
    } catch (Throwable t) {
      check("ffimh-long-ran", false, t.toString());
    }
    try {
      mallocFreePaths();
    } catch (Throwable t) {
      check("ffimh-malloc-ran", false, t.toString());
    }
    try {
      realpathPaths();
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
    try {
      check("ffimh-tier2-rerun", RtsTier2AndDefectsCheck.run() == 0, "tier2 regressions");
    } catch (Throwable t) {
      check("ffimh-tier2-ran", false, t.toString());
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

  // ---------------------------------------------------------- site cache

  private static void siteCacheIdentity() {
    FfiCallSite a = MallocOps.lookupCallSite("abs", FfiCallSite.REP_INT32, new int[] {FfiCallSite.REP_INT32});
    FfiCallSite b = MallocOps.lookupCallSite("  abs  ", FfiCallSite.REP_INT32, new int[] {FfiCallSite.REP_INT32});
    check("ffimh-cache-same", a == b, "same key must hit");
    FfiCallSite c =
        MallocOps.lookupCallSite("abs", FfiCallSite.REP_INT64, new int[] {FfiCallSite.REP_INT64});
    check("ffimh-cache-res", c != a, "result rep must miss");
    FfiCallSite d =
        MallocOps.lookupCallSite(
            "abs", FfiCallSite.REP_INT32, new int[] {FfiCallSite.REP_INT64});
    check("ffimh-cache-arg", d != a, "arg rep must miss");
    FfiCallSite e =
        MallocOps.lookupCallSite("labs", FfiCallSite.REP_INT64, new int[] {FfiCallSite.REP_INT64});
    check("ffimh-cache-sym", e != a && e != c, "symbol must miss");
    check("ffimh-cache-kind", a.kind() == FfiCallSite.SpecialKind.NONE, "abs is general");
    check("ffimh-cache-prebound", a.mh != null && a.desc != null && a.symbolAddr != null,
        "general site must pre-bind");
    check("ffimh-cache-no-fp", !a.hasAnyDoubleOrFloat, "abs has no float/double");
  }

  // ---------------------------------------------------------- special kinds

  private static void expectKind(String symbol, FfiCallSite.SpecialKind kind) {
    int res = kind == FfiCallSite.SpecialKind.STAT_MTIME ? FfiCallSite.REP_INT64 : FfiCallSite.REP_INT32;
    int[] args;
    if (kind == FfiCallSite.SpecialKind.CREATE_ADJUSTOR) {
      args = new int[] {FfiCallSite.REP_ADDR, FfiCallSite.REP_ADDR};
    } else if (kind == FfiCallSite.SpecialKind.FREE_ADJUSTOR) {
      args = new int[] {FfiCallSite.REP_ADDR};
    } else if (kind == FfiCallSite.SpecialKind.STAT_MTIME) {
      args = new int[] {FfiCallSite.REP_ADDR};
    } else if (kind == FfiCallSite.SpecialKind.LOCK_FILE
        || kind == FfiCallSite.SpecialKind.UNLOCK_FILE) {
      args = new int[] {FfiCallSite.REP_INT64};
    } else {
      args = new int[0];
    }
    FfiCallSite site = MallocOps.lookupCallSite(symbol, res, args);
    check("ffimh-kind-" + symbol, site.kind() == kind,
        "got " + site.kind() + " want " + kind);
  }

  private static void specialKinds() {
    expectKind("malloc", FfiCallSite.SpecialKind.MALLOC);
    expectKind("calloc", FfiCallSite.SpecialKind.CALLOC);
    expectKind("realloc", FfiCallSite.SpecialKind.REALLOC);
    expectKind("free", FfiCallSite.SpecialKind.FREE);
    expectKind("strerror", FfiCallSite.SpecialKind.STRERROR);
    expectKind("realpath", FfiCallSite.SpecialKind.REALPATH);
    expectKind("open", FfiCallSite.SpecialKind.OPEN);
    expectKind("close", FfiCallSite.SpecialKind.CLOSE);
    expectKind("read", FfiCallSite.SpecialKind.READ);
    expectKind("write", FfiCallSite.SpecialKind.WRITE);
    expectKind("lseek", FfiCallSite.SpecialKind.LSEEK);
    expectKind("dup", FfiCallSite.SpecialKind.DUP);
    expectKind("dup2", FfiCallSite.SpecialKind.DUP2);
    expectKind("isatty", FfiCallSite.SpecialKind.ISATTY);
    expectKind("unlink", FfiCallSite.SpecialKind.UNLINK);
    expectKind("access", FfiCallSite.SpecialKind.ACCESS);
    expectKind("chmod", FfiCallSite.SpecialKind.CHMOD);
    expectKind("getpid", FfiCallSite.SpecialKind.GETPID);
    expectKind("umask", FfiCallSite.SpecialKind.UMASK);
    expectKind("__hscore_st_mtime", FfiCallSite.SpecialKind.STAT_MTIME);
    expectKind("lockFile", FfiCallSite.SpecialKind.LOCK_FILE);
    expectKind("unlockFile", FfiCallSite.SpecialKind.UNLOCK_FILE);
    expectKind("createAdjustor", FfiCallSite.SpecialKind.CREATE_ADJUSTOR);
    expectKind("freeHaskellFunctionPtr", FfiCallSite.SpecialKind.FREE_ADJUSTOR);
    expectKind("rts_getThreadId", FfiCallSite.SpecialKind.RTS_SHIM);
    expectKind("__hscore_get_errno", FfiCallSite.SpecialKind.RTS_SHIM);
    expectKind("hs_try_putmvar", FfiCallSite.SpecialKind.RTS_SHIM);
    expectKind("strlen", FfiCallSite.SpecialKind.NONE);
    expectKind("memcmp", FfiCallSite.SpecialKind.NONE);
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

  // ---------------------------------------------------------- long fast path on real C

  private static void longRealFunctions() {
    Addr hello = cString("hello");
    try {
      long helloBits = FfiCallSite.addressBits(hello);
      long len =
          MallocOps.invokeForeignLong1(
              "strlen", FfiCallSite.REP_WORD64, FfiCallSite.REP_ADDR, helloBits);
      check("ffimh-long-strlen", len == 5L, "got " + len);
      long neg =
          MallocOps.invokeForeignLong1(
              "abs", FfiCallSite.REP_INT32, FfiCallSite.REP_INT32, -12345L);
      check("ffimh-long-abs", neg == 12345L, "got " + neg);
      long pid = MallocOps.invokeForeignLong0("getpid", FfiCallSite.REP_INT32);
      check("ffimh-long-getpid", pid > 0L, "got " + pid);
      Object boxedPid = MallocOps.invokeForeign("getpid", "->int32", new Object[0]);
      check("ffimh-long-getpid-match",
          boxedPid instanceof Number n && n.longValue() == pid,
          "boxed=" + boxedPid + " fast=" + pid);
      Addr ab = cString("abc");
      Addr abd = cString("abd");
      try {
        long abBits = FfiCallSite.addressBits(ab);
        long abdBits = FfiCallSite.addressBits(abd);
        long eq =
            MallocOps.invokeForeignLong3(
                "memcmp",
                FfiCallSite.REP_INT32,
                FfiCallSite.REP_ADDR,
                FfiCallSite.REP_ADDR,
                FfiCallSite.REP_WORD64,
                abBits,
                abBits,
                3L);
        check("ffimh-long-memcmp", eq == 0L, "got " + eq);
        long lt =
            MallocOps.invokeForeignLong3(
                "memcmp",
                FfiCallSite.REP_INT32,
                FfiCallSite.REP_ADDR,
                FfiCallSite.REP_ADDR,
                FfiCallSite.REP_WORD64,
                abBits,
                abdBits,
                3L);
        check("ffimh-long-memcmp-lt", lt < 0L, "got " + lt);
      } finally {
        ownerOf(ab).close();
        ownerOf(abd).close();
      }
    } finally {
      ownerOf(hello).close();
    }
  }

  // ---------------------------------------------------------- malloc/free both paths

  private static void mallocFreePaths() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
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
      long bits =
          MallocOps.invokeForeignLong1(
              "malloc", FfiCallSite.REP_ADDR, FfiCallSite.REP_WORD64, 16L);
      check("ffimh-malloc-long-nonnull", bits != 0L, "got 0");
      MallocOps.invokeForeignVoid1("free", FfiCallSite.REP_ADDR, bits);
      check("ffimh-free-void1", true, null);
      long zero =
          MallocOps.invokeForeignLong1(
              "calloc", FfiCallSite.REP_ADDR, FfiCallSite.REP_WORD64, 8L);
      check("ffimh-calloc-long-nonnull", zero != 0L, "got 0");
      MallocOps.invokeForeignVoid1("free", FfiCallSite.REP_ADDR, zero);
      check("ffimh-calloc-free", true, null);
      long grown =
          MallocOps.invokeForeignLong2(
              "realloc",
              FfiCallSite.REP_ADDR,
              FfiCallSite.REP_ADDR,
              FfiCallSite.REP_WORD64,
              0L,
              24L);
      check("ffimh-realloc-long-nonnull", grown != 0L, "got 0");
      MallocOps.invokeForeignVoid1("free", FfiCallSite.REP_ADDR, grown);
      check("ffimh-realloc-free", true, null);
      NativeSegment zseg = new NativeSegment(16);
      try {
        for (int i = 0; i < 16; i++) {
          zseg.setByte(i, (byte) (i + 1));
        }
        long zbits = FfiCallSite.addressBits(zseg.addr(0));
        MallocOps.invokeForeignVoid2(
            "bzero", FfiCallSite.REP_ADDR, FfiCallSite.REP_WORD64, zbits, 16L);
        boolean zeroed = true;
        for (int i = 0; i < 16; i++) {
          zeroed &= zseg.getByte(i) == 0;
        }
        check("ffimh-bzero-void2", zeroed, "bzero did not clear");
      } finally {
        zseg.close();
      }
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- realpath both paths

  private static void realpathPaths() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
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
      long pathBits = FfiCallSite.addressBits(pathAddr);
      long resolved =
          MallocOps.invokeForeignLong2(
              "realpath",
              FfiCallSite.REP_ADDR,
              FfiCallSite.REP_ADDR,
              FfiCallSite.REP_ADDR,
              pathBits,
              0L);
      check("ffimh-realpath-long-nonnull", resolved != 0L, "got 0");
      MallocOps.invokeForeignVoid1("free", FfiCallSite.REP_ADDR, resolved);
      check("ffimh-realpath-long-free", true, null);
    } finally {
      pathSeg.close();
      bufSeg.close();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- errno still captured

  private static void errnoStillCaptured() {
    DeviceErrno.set(DeviceErrno.EIO);
    Object rc =
        MallocOps.invokeForeignLong2(
            "open",
            FfiCallSite.REP_INT32,
            FfiCallSite.REP_ADDR,
            FfiCallSite.REP_INT32,
            FfiCallSite.addressBits(cString("/ghcjvm-ffi-mh-missing/x")),
            0L);
    check("ffimh-errno-rc", ((Number) rc).longValue() == -1L, "got " + rc);
    check("ffimh-errno-captured", DeviceErrno.get() == 2, "errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
  }

  // ---------------------------------------------------------- 100k benchmark

  private static void benchmark() {
    int[] abs1 = new int[] {FfiCallSite.REP_INT32};
    FfiCallSite site = MallocOps.lookupCallSite("abs", FfiCallSite.REP_INT32, abs1);
    for (int i = 0; i < 20_000; i++) {
      site.invokeLong1(-12345L);
    }
    long sink = 0L;
    long startCached = System.nanoTime();
    for (int i = 0; i < 100_000; i++) {
      sink += site.invokeLong1(-12345L);
    }
    long cachedNs = System.nanoTime() - startCached;
    check("ffimh-perf-correct", sink == 100_000L * 12345L, "sink=" + sink);
    final int uncachedIters = 1_000;
    long startUncached = System.nanoTime();
    long sink2 = 0L;
    for (int i = 0; i < uncachedIters; i++) {
      sink2 += FfiCallSite.fresh("abs", FfiCallSite.REP_INT32, abs1).invokeLong1(-12345L);
    }
    long uncachedNs = System.nanoTime() - startUncached;
    check("ffimh-perf-uncached-correct", sink2 == (long) uncachedIters * 12345L, "sink=" + sink2);
    double cachedPer = (double) cachedNs / 100_000.0;
    double uncachedPer = (double) uncachedNs / (double) uncachedIters;
    double speedup = uncachedPer / Math.max(1.0, cachedPer);
    System.out.println(
        "ffimh-perf cached-ns/op="
            + (long) cachedPer
            + " uncached-ns/op="
            + (long) uncachedPer
            + " speedup="
            + String.format(java.util.Locale.ROOT, "%.1f", speedup)
            + "x");
    check("ffimh-perf-faster", speedup > 1.5, "speedup=" + speedup + "x");
  }
}