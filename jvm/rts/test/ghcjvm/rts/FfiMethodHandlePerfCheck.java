// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.ArrayList;
import java.util.EnumSet;
import java.util.List;
import java.util.Set;

/**
 * WT-1B: correctness of the {@link MallocOps#invokeForeign} downcall fast
 * path on real C functions: the pre-computed {@code spreaderMh} exact
 * spreader plus the allocation-free primitive-argument path.
 *
 * <p>Every downcall check goes through the single boxed {@link
 * MallocOps#invokeForeign} entry point, so unsigned conversions,
 * libc-heap owner wrapping, errno capture, and the {@code spreaderMh}
 * fast path are all exercised exactly as production calls exercise them.
 * The borrow/lease checks allocate via {@code invokeForeign("malloc",
 * ...)} but exercise {@code MallocOps.free} directly, exactly as
 * production frees do. Also carries regression checks for every {@code
 * gpt-6-astra} review finding: unsigned {@code word8}/{@code word16}/
 * {@code word32} results, zero-arg {@code <dynamic>} calls (including a
 * live adjustor-stub call), static {@code Addr} arguments, {@code
 * __hscore_open} variadic classification (including {@code O_CREAT} mode
 * bits), two-argument {@code calloc}, and {@code free} borrow/lease
 * refusals.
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
      unsignedWord8And16();
    } catch (Throwable t) {
      check("ffimh-word816-ran", false, t.toString());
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
      hscoreOpenMode();
    } catch (Throwable t) {
      check("ffimh-open-mode-ran", false, t.toString());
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
      preResolvedPlans();
    } catch (Throwable t) {
      check("ffimh-plan-ran", false, t.toString());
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

  private static void unsignedWord8And16() {
    // gpt-6-astra: word8/word16 results must widen without sign extension.
    // htons(0x00ff) is 0xff00: a signed 16-bit read would report -256.
    Object w16 =
        MallocOps.invokeForeign("htons", "word16->word16", new Object[] {0x00ffL});
    check("ffimh-word16-nosign",
        w16 instanceof Number n && n.longValue() == 65280L, "got " + w16);
    // abs(-200) is 200: a signed 8-bit read would report -56.
    Object w8 =
        MallocOps.invokeForeign("abs", "int32->word8", new Object[] {-200L});
    check("ffimh-word8-nosign",
        w8 instanceof Number n && n.longValue() == 200L, "got " + w8);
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
    // Invoking the stub address through <dynamic> evaluates the wrapped
    // closure with zero arguments: the W1(42) stable referent must come
    // back as 42 (a create-only check would pass even if the stub path
    // never ran). The adjustor owns the stable pointer once created:
    // freeing the stub releases it, so the explicit free below only runs
    // when creation itself failed.
    Info answerInfo =
        Info.constructor(
            "ghcjvm-rts:FfiMethodHandlePerfCheck.answer", 0, new byte[0], new String[0]);
    StableTable.StablePtr hptr = StableTable.RUNTIME.mkPtr(new Con.W1(answerInfo, 42L));
    Addr typeAddr = cString("l");
    boolean hptrLive = true;
    try {
      Object stub =
          MallocOps.invokeForeign(
              "createAdjustor", "addr,addr,addr->addr", new Object[] {hptr, 0L, typeAddr});
      check("ffimh-adjustor-zero-created", stub instanceof Addr, "got " + stub);
      if (stub instanceof Addr stubAddr) {
        Object stubRes =
            MallocOps.invokeForeign("<dynamic>", "addr->int64", new Object[] {stubAddr});
        check("ffimh-adjustor-zero-called",
            stubRes instanceof Number n && n.longValue() == 42L, "got " + stubRes);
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

  private static void hscoreOpenMode() {
    // gpt-6-astra: the third (variadic) argument must actually reach the
    // kernel as open's mode. Without firstVariadicArg(2) the call reads
    // stack garbage instead of x2 for mode on arm64, so the created file
    // would not land at exactly 0600.
    Path dir = null;
    Path probe = null;
    Addr pathAddr = null;
    try {
      dir = Files.createTempDirectory("ghcjvm-ffimh-open");
      probe = dir.resolve("mode-probe");
      boolean isMac = System.getProperty("os.name", "").contains("Mac");
      long flags = isMac ? 0x0202L : 0x0042L; // O_CREAT|O_RDWR
      pathAddr = cString(probe.toString());
      Object fdObj =
          MallocOps.invokeForeign(
              "__hscore_open", "addr,int32,int32->int32",
              new Object[] {pathAddr, flags, 384L});
      check("ffimh-open-mode-fd",
          fdObj instanceof Number n && n.longValue() >= 0L, "fd=" + fdObj);
      if (fdObj instanceof Number fd) {
        Object rc =
            MallocOps.invokeForeign(
                "close", "int32->int32", new Object[] {fd.longValue()});
        check("ffimh-open-mode-close",
            rc instanceof Number n && n.longValue() == 0L, "rc=" + rc);
      }
      Set<PosixFilePermission> perms;
      try {
        perms = Files.getPosixFilePermissions(probe);
      } catch (UnsupportedOperationException uoe) {
        check("ffimh-open-mode-perms", false, "no POSIX permissions: " + uoe);
        return;
      }
      check("ffimh-open-mode-perms",
          perms.equals(EnumSet.of(
              PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE)),
          "perms=" + perms);
    } catch (IOException ioe) {
      check("ffimh-open-mode-failed", false, ioe.toString());
    } finally {
      if (pathAddr != null) {
        ownerOf(pathAddr).close();
      }
      if (probe != null) {
        try {
          Files.deleteIfExists(probe);
        } catch (IOException ignored) {
        }
      }
      if (dir != null) {
        try {
          Files.deleteIfExists(dir);
        } catch (IOException ignored) {
        }
      }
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
    // malloc through the boxed path, freed via MallocOps.free directly,
    // plus D-124 under a lease.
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

  // ---------------------------------------------------------- pre-resolved plans

  private static void preResolvedPlans() {
    // A static C symbol pre-resolves to a reusable plan; the plan path answers
    // identically to the boxed path.
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("ffimh-plan-abs-nonnull", absPlan != null, "got null");
    Object viaInvoke =
        MallocOps.invokeForeign("abs", "int32->int32", new Object[] {-12345L});
    Object viaPlan = MallocOps.invokeForeignPlan(
        absPlan, "abs", "int32->int32", new Object[] {-12345L});
    check("ffimh-plan-abs-matches",
        viaPlan instanceof Number n
            && viaInvoke instanceof Number m
            && n.longValue() == 12345L
            && m.longValue() == 12345L,
        "invoke=" + viaInvoke + " plan=" + viaPlan);
    long one = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
    check("ffimh-plan-1l", one == 12345L, "got " + one);
    // A null plan falls back to the boxed path with identical semantics.
    Object fb = MallocOps.invokeForeignPlan(
        null, "abs", "int32->int32", new Object[] {-7L});
    check("ffimh-plan-null-fallback",
        fb instanceof Number n && n.longValue() == 7L, "got " + fb);
    // Special symbols have no plan and fall back cleanly.
    check("ffimh-plan-dynamic-null",
        MallocOps.resolveDowncallPlan("<dynamic>", "addr->int32") == null, "got a plan");
    check("ffimh-plan-intercept-null",
        MallocOps.resolveDowncallPlan("rts_getThreadId", "->int64") == null, "got a plan");
    check("ffimh-plan-adjustor-null",
        MallocOps.resolveDowncallPlan("createAdjustor", "addr,addr,addr->addr") == null,
        "got a plan");
    // The __hscore_open rename resolves to the same cached plan as open.
    Object hscorePlan =
        MallocOps.resolveDowncallPlan("__hscore_open", "addr,int32,int32->int32");
    Object openPlan = MallocOps.resolveDowncallPlan("open", "addr,int32,int32->int32");
    check("ffimh-plan-hscore-open-shared",
        hscorePlan != null && hscorePlan == openPlan, "plans differ");
    String prev = allowUserFfi("true");
    try {
      // malloc through the plan path keeps the libc-heap borrow, lease, and
      // free semantics of the boxed path.
      Object mallocPlan = MallocOps.resolveDowncallPlan("malloc", "word64->addr");
      check("ffimh-plan-malloc-nonnull", mallocPlan != null, "got null");
      Object out = MallocOps.invokeForeignPlan(
          mallocPlan, "malloc", "word64->addr", new Object[] {32L});
      if (out instanceof Addr a && a.owner instanceof NativeSegment seg) {
        check("ffimh-plan-malloc-libc", seg.isLibcHeapBorrow(), "not a libc borrow");
        NativeOpLease lease = NativeOpLease.acquireSpan(a, 32L);
        boolean leaseThrew = false;
        try {
          MallocOps.free(a);
        } catch (IllegalStateException e) {
          leaseThrew =
              e.getMessage() != null && e.getMessage().contains("NativeOpLease");
        } finally {
          lease.release();
        }
        check("ffimh-plan-lease-refused", leaseThrew, "free under a lease did not refuse");
        check("ffimh-plan-lease-still-open", !seg.isClosed(), "refused free closed it");
        MallocOps.free(a);
        check("ffimh-plan-free-after-release", seg.isClosed(), "free after release failed");
      } else {
        check("ffimh-plan-malloc-addr", false, "malloc did not return native Addr: " + out);
      }
      // Two-argument unboxed path with identical errno capture.
      Object dupPlan = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
      check("ffimh-plan-dup2-nonnull", dupPlan != null, "got null");
      DeviceErrno.set(0);
      Object rcBoxed = MallocOps.invokeForeign(
          "dup2", "int32,int32->int32", new Object[] {999991L, 999992L});
      int errBoxed = DeviceErrno.get();
      DeviceErrno.set(0);
      long rcPlan =
          MallocOps.invokeForeignPlan2L(dupPlan, "dup2", "int32,int32->int32", 999991L, 999992L);
      int errPlan = DeviceErrno.get();
      check("ffimh-plan-dup2-errno-identical",
          rcBoxed instanceof Number b
              && b.longValue() == -1L
              && rcPlan == -1L
              && errBoxed == errPlan
              && errPlan != 0,
          "boxed=" + rcBoxed + "/" + errBoxed + " plan=" + rcPlan + "/" + errPlan);
      DeviceErrno.set(0);
    } finally {
      restoreUserFfi(prev);
    }
    // Throughput of the plan paths (ok-prefixed like ffimh-perf).
    for (int i = 0; i < 20_000; i++) {
      MallocOps.invokeForeignPlan(absPlan, "abs", "int32->int32", new Object[] {-12345L});
    }
    long sink = 0L;
    long start = System.nanoTime();
    for (int i = 0; i < 100_000; i++) {
      Object v = MallocOps.invokeForeignPlan(
          absPlan, "abs", "int32->int32", new Object[] {-12345L});
      sink += ((Number) v).longValue();
    }
    long planNs = System.nanoTime() - start;
    long sink2 = 0L;
    start = System.nanoTime();
    for (int i = 0; i < 100_000; i++) {
      sink2 += MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
    }
    long oneNs = System.nanoTime() - start;
    check("ffimh-plan-correct",
        sink == 100_000L * 12345L && sink2 == 100_000L * 12345L,
        "sink=" + sink + " sink2=" + sink2);
    System.out.println("ok ffimh-plan-perf plan-ns/op=" + planNs / 100_000L
        + " 1l-ns/op=" + oneNs / 100_000L + " calls=100000");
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
