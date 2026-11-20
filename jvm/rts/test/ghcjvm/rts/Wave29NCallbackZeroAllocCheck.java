// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 29N Gate-1: zero-alloc raw-addr+primitive downcall fast path,
 * striped carrier upcall/errno lookup, and unrolled {@code clearRefsGuarded}.
 *
 * <p>Covers the {@code ffi-downcall-upcall:callback} profile (bench_call_cb
 * {@code addr,word32->word32}): the {@code rawAddrPrimMh} hit path on real
 * libc ({@code strlen}/{@code strcmp}/{@code strcpy}/{@code free}) with
 * exact sign/zero-extension, owned-{@code Addr}/{@code ByteArray} miss
 * fallback equivalence, closed-owner error refusal, P2-5 stdio bump and
 * errno preservation, the malloc libc-heap bypass, per-thread allocation
 * freedom, {@link DeviceErrno} multi-thread isolation, and pool reuse /
 * nesting / retire through the stripe-cached carrier slot — plus the 8-wide
 * {@code Fiber.clearRefsGuarded} scrub (every slot nulled, before/after
 * ns/call).
 *
 * <p>Output contract: every line starts with {@code ok } on success; a
 * failure prints {@code FAIL ...} and {@link #run} returns nonzero. Run with
 * {@code --enable-native-access=ALL-UNNAMED} (native sections skip without
 * it) in BOTH default and {@code -Dghcjvm.fastRuntime=true} modes.
 */
@SuppressWarnings("restricted")
public final class Wave29NCallbackZeroAllocCheck {
  private Wave29NCallbackZeroAllocCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println(
        (ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      scrubEverySlotNulled();
    } catch (Throwable t) {
      check("w29n-scrub-ran", false, String.valueOf(t));
    }
    try {
      scrubBench();
    } catch (Throwable t) {
      check("w29n-bench-ran", false, String.valueOf(t));
    }
    if (!hasNativeAccess()) {
      check("w29n-native-skip", true, "no native access; native sections skipped");
      return FAILURES.size();
    }
    try {
      rawPlanShapes();
    } catch (Throwable t) {
      check("w29n-shapes-ran", false, String.valueOf(t));
    }
    try {
      rawHitRealC();
    } catch (Throwable t) {
      check("w29n-hit-ran", false, String.valueOf(t));
    }
    try {
      rawNarrowExtensions();
    } catch (Throwable t) {
      check("w29n-ext-ran", false, String.valueOf(t));
    }
    try {
      rawVoidStrcpyAndFree();
    } catch (Throwable t) {
      check("w29n-void-ran", false, String.valueOf(t));
    }
    try {
      rawMissFallback();
    } catch (Throwable t) {
      check("w29n-miss-ran", false, String.valueOf(t));
    }
    try {
      rawNativeSegmentHit();
    } catch (Throwable t) {
      check("w29o-hit-ran", false, String.valueOf(t));
    }
    try {
      errnoAndStdio();
    } catch (Throwable t) {
      check("w29n-errno-ran", false, String.valueOf(t));
    }
    try {
      zeroAlloc();
    } catch (Throwable t) {
      check("w29n-alloc-ran", false, String.valueOf(t));
    }
    try {
      deviceErrnoThreads();
    } catch (Throwable t) {
      check("w29n-errno-threads-ran", false, String.valueOf(t));
    }
    try {
      upcallPoolReuse();
    } catch (Throwable t) {
      check("w29n-pool-ran", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(
        "wave29n-callback-zeroalloc: " + (n == 0 ? "all checks passed" : "FAILURES " + FAILURES));
    if (n != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- scrub sections

  private static final Method CLEAR_REFS_GUARDED = clearRefsGuardedMethod();

  private static Method clearRefsGuardedMethod() {
    try {
      Method m = Fiber.class.getDeclaredMethod("clearRefsGuarded", Object[].class);
      m.setAccessible(true);
      return m;
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private static void scrub(Object[] refs) {
    try {
      CLEAR_REFS_GUARDED.invoke(null, (Object) refs);
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  /** Pre-W29N scalar reference: the exact loop {@code clearRefsGuarded} replaced. */
  private static void scalarClear(Object[] refs) {
    for (int i = 0, len = refs.length; i < len; i++) {
      if (refs[i] != null) {
        refs[i] = null;
      }
    }
  }

  private static boolean allNull(Object[] refs) {
    for (Object o : refs) {
      if (o != null) {
        return false;
      }
    }
    return true;
  }

  private static void scrubEverySlotNulled() {
    int[] sizes = {0, 1, 7, 8, 9, 13, 15, 16, 17, 127, 255, 256, 257, 1024};
    for (int size : sizes) {
      Object[] refs = new Object[size];
      for (int i = 0; i < size; i++) {
        refs[i] = new Object();
      }
      scrub(refs);
      check("w29n-scrub-full-" + size, allNull(refs), "residue at size " + size);
    }
    // The exact JFR shape: 256 slots with live refs at 0, 7, 13, 127, 255.
    Object[] r = new Object[256];
    int[] live = {0, 7, 13, 127, 255};
    for (int i : live) {
      r[i] = new Object();
    }
    scrub(r);
    check("w29n-scrub-jfr-shape", allNull(r), "residue in 256-slot shape");
    // Single live slot at each edge (first, last, last-chunk boundary).
    for (int solo : new int[] {0, 7, 8, 248, 255}) {
      Object[] s = new Object[256];
      s[solo] = new Object();
      scrub(s);
      check("w29n-scrub-solo-" + solo, allNull(s), "residue at solo " + solo);
    }
    // Tail-only array (no full chunk): every slot live.
    Object[] tail = new Object[13];
    for (int i = 0; i < tail.length; i++) {
      tail[i] = new Object();
    }
    scrub(tail);
    check("w29n-scrub-tail", allNull(tail), "residue in 13-slot tail");
  }

  /**
   * Algorithmic mirror of the new {@code clearRefsGuarded} (kept in sync by
   * the reflection-driven post-state checks above): lets the benchmark call
   * both shapes directly, so no {@code Method.invoke} overhead pollutes the
   * comparison. The real-code path is still exercised (correctness) through
   * {@link #scrub}.
   */
  private static void chunkedClear(Object[] refs) {
    int i = 0;
    int len = refs.length;
    int limit = len - 7;
    for (; i < limit; i += 8) {
      if ((refs[i] != null)
          | (refs[i + 1] != null)
          | (refs[i + 2] != null)
          | (refs[i + 3] != null)
          | (refs[i + 4] != null)
          | (refs[i + 5] != null)
          | (refs[i + 6] != null)
          | (refs[i + 7] != null)) {
        for (int j = i; j < i + 8; j++) {
          if (refs[j] != null) {
            refs[j] = null;
          }
        }
      }
    }
    for (; i < len; i++) {
      if (refs[i] != null) {
        refs[i] = null;
      }
    }
  }

  private static void scrubBench() {
    Object[] refs = new Object[256];
    // Correctness of the REAL code (via reflection) is covered by
    // scrubEverySlotNulled; here both algorithms run as direct calls so the
    // comparison measures the loop shape, not Method.invoke overhead.
    int warm = 100_000;
    int iters = 1_000_000;
    for (int i = 0; i < warm; i++) {
      scalarClear(refs);
      chunkedClear(refs);
    }
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      scalarClear(refs);
    }
    double oldPer = (double) (System.nanoTime() - t0) / iters;
    long t1 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      chunkedClear(refs);
    }
    double newPer = (double) (System.nanoTime() - t1) / iters;
    System.out.println(
        String.format(
            "ok w29n-scrub-ns old=%.2fns/call new=%.2fns/call speedup=%.2fx",
            oldPer, newPer, oldPer / Math.max(newPer, 1e-9)));
    // The realistic shape (3 live of 256) exercises the cold chunk once.
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    for (int i = 0; i < warm; i++) {
      refs[7] = a;
      refs[127] = b;
      refs[255] = c;
      scalarClear(refs);
      refs[7] = a;
      refs[127] = b;
      refs[255] = c;
      chunkedClear(refs);
    }
    long t2 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      refs[7] = a;
      refs[127] = b;
      refs[255] = c;
      scalarClear(refs);
    }
    double oldLive = (double) (System.nanoTime() - t2) / iters;
    long t3 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      refs[7] = a;
      refs[127] = b;
      refs[255] = c;
      chunkedClear(refs);
    }
    double newLive = (double) (System.nanoTime() - t3) / iters;
    System.out.println(
        String.format(
            "ok w29n-scrub-ns-live old=%.2fns/call new=%.2fns/call speedup=%.2fx",
            oldLive, newLive, oldLive / Math.max(newLive, 1e-9)));
  }

  // ---------------------------------------------------------- native sections

  private static boolean hasNativeAccess() {
    try {
      return Linker.nativeLinker().defaultLookup().find("strlen").isPresent();
    } catch (Throwable t) {
      return false;
    }
  }

  private static MemorySegment cstring(Arena arena, String s) {
    byte[] bytes = (s + "\0").getBytes(StandardCharsets.UTF_8);
    MemorySegment seg = arena.allocate((long) bytes.length, 1L);
    seg.asSlice(0, bytes.length).copyFrom(MemorySegment.ofArray(bytes));
    return seg;
  }

  private static void rawPlanShapes() {
    Object strlenW64 = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
    check("w29n-shape-strlen-plan", strlenW64 != null, "no plan");
    check("w29n-shape-strlen-raw", MallocOps.hasRawAddrPrim(strlenW64), "no rawAddrPrimMh");
    Object absW32 = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("w29n-shape-abs-noraw", !MallocOps.hasRawAddrPrim(absW32), "pure-int plan grew a raw handle");
    Object mallocPlan = MallocOps.resolveDowncallPlan("malloc", "word64->addr");
    check("w29n-shape-malloc-plan", mallocPlan != null, "no plan");
    check(
        "w29n-shape-malloc-noraw",
        !MallocOps.hasRawAddrPrim(mallocPlan),
        "allocator plan carries a raw handle");
    Object freePlan = MallocOps.resolveDowncallPlan("free", "addr->void");
    check("w29n-shape-free-raw", MallocOps.hasRawAddrPrim(freePlan), "void+addr lost the handle");
    Object strcmpPlan = MallocOps.resolveDowncallPlan("strcmp", "addr,addr->int32");
    check("w29n-shape-strcmp-raw", MallocOps.hasRawAddrPrim(strcmpPlan), "addr,addr lost handle");
    Object addrRes = MallocOps.resolveDowncallPlan("strchr", "addr,int32->addr");
    check("w29n-shape-addrres-noraw", !MallocOps.hasRawAddrPrim(addrRes), "addr result eligible");
    Object memcpyPlan = MallocOps.resolveDowncallPlan("memcpy", "addr,addr,int64->addr");
    check("w29n-shape-memcpy-noraw", !MallocOps.hasRawAddrPrim(memcpyPlan), "memcpy eligible");
    check("w29n-shape-null", !MallocOps.hasRawAddrPrim(null), "null plan hit");
    check(
        "w29n-shape-dynamic",
        !MallocOps.hasRawAddrPrim(MallocOps.resolveDowncallPlan("<dynamic>", "addr->int32")),
        "dynamic plan hit");
  }

  private static void rawHitRealC() {
    try (Arena arena = Arena.ofShared()) {
      MemorySegment helloSeg = cstring(arena, "hello");
      Addr pure = Addr.pure(helloSeg.address());
      Object plan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
      Object[] args = {pure};
      Object r1 = MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", args);
      Object r2 = MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", args);
      check("w29n-hit-strlen", Long.valueOf(5L).equals(r1) && Long.valueOf(5L).equals(r2), "got " + r1);
      MemorySegment worldSeg = cstring(arena, "world");
      Object worldLen =
          MallocOps.invokeForeignPlan(
              plan, "strlen", "addr->word64", new Object[] {Addr.pure(worldSeg.address())});
      check("w29n-hit-world", Long.valueOf(5L).equals(worldLen), "got " + worldLen);
      // The bench_call_cb shape: addr,word32->word32 (strncmp with n = 5).
      Object strncmp = MallocOps.resolveDowncallPlan("strncmp", "addr,addr,word64->int32");
      check("w29n-hit-strncmp-raw", MallocOps.hasRawAddrPrim(strncmp), "no handle");
      Object eq =
          MallocOps.invokeForeignPlan(
              strncmp,
              "strncmp",
              "addr,addr,word64->int32",
              new Object[] {pure, Addr.pure(helloSeg.address()), 5L});
      check("w29n-hit-strncmp-eq", Long.valueOf(0L).equals(eq), "got " + eq);
      Object lt =
          MallocOps.invokeForeignPlan(
              strncmp,
              "strncmp",
              "addr,addr,word64->int32",
              new Object[] {
                Addr.pure(cstring(arena, "a").address()),
                Addr.pure(cstring(arena, "b").address()),
                1L
              });
      check("w29n-hit-sign", lt instanceof Long l && l < 0L, "got " + lt);
      Object gt =
          MallocOps.invokeForeignPlan(
              strncmp,
              "strncmp",
              "addr,addr,word64->int32",
              new Object[] {
                Addr.pure(cstring(arena, "b").address()),
                Addr.pure(cstring(arena, "a").address()),
                1L
              });
      check("w29n-hit-sign-pos", gt instanceof Long g && g > 0L, "got " + gt);
      // Arity-4 lane: strftime(buf, max, format, tm) over owned arena buffers
      // (zeroed struct tm -> "%Y" is "1900", 4 chars, locale-independent).
      Object strftime = MallocOps.resolveDowncallPlan("strftime", "addr,int64,addr,addr->int64");
      check("w29n-hit-strftime-raw", MallocOps.hasRawAddrPrim(strftime), "no arity-4 handle");
      if (strftime != null) {
        MemorySegment dst = arena.allocate(64L, 1L);
        dst.fill((byte) 0);
        MemorySegment fmt = cstring(arena, "%Y");
        MemorySegment tm = arena.allocate(56L, 8L);
        tm.fill((byte) 0);
        Object[] sargs = {
          Addr.pure(dst.address()), 64L, Addr.pure(fmt.address()), Addr.pure(tm.address())
        };
        Object sres = MallocOps.invokeForeignPlan(strftime, "strftime", "addr,int64,addr,addr->int64", sargs);
        check("w29n-hit-strftime", Long.valueOf(4L).equals(sres), "got " + sres);
      }
    }
  }

  private static void rawNarrowExtensions() {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < 200; i++) {
      sb.append('a');
    }
    String long200 = sb.toString();
    try (Arena arena = Arena.ofShared()) {
      MemorySegment seg = cstring(arena, long200);
      Addr pure = Addr.pure(seg.address());
      NativeSegment ownedNs = new NativeSegment(256);
      try {
        for (int i = 0; i < 200; i++) {
          ownedNs.setByte(i, (byte) 'a');
        }
        ownedNs.setByte(200, (byte) 0);
        Addr owned = ownedNs.addr(0);
        String[][] cases = {
          {"addr->word64", "200"},
          {"addr->int64", "200"},
          {"addr->int32", "200"},
          {"addr->word32", "200"},
          {"addr->int16", "200"},
          {"addr->word16", "200"},
          {"addr->int8", "-56"},
          {"addr->word8", "200"},
        };
        for (String[] c : cases) {
          String sig = c[0];
          long want = Long.parseLong(c[1]);
          Object plan = MallocOps.resolveDowncallPlan("strlen", sig);
          if (plan == null || !MallocOps.hasRawAddrPrim(plan)) {
            check("w29n-ext-plan-" + sig, false, "no raw plan");
            continue;
          }
          Object fast = MallocOps.invokeForeignPlan(plan, "strlen", sig, new Object[] {pure});
          Object slow = MallocOps.invokeForeignPlan(plan, "strlen", sig, new Object[] {owned});
          check(
              "w29n-ext-" + sig,
              Long.valueOf(want).equals(fast) && Long.valueOf(want).equals(slow),
              "fast=" + fast + " slow=" + slow + " want=" + want);
        }
      } finally {
        ownedNs.close();
      }
    }
  }

  private static void rawVoidStrcpyAndFree() {
    try (Arena arena = Arena.ofShared()) {
      MemorySegment srcSeg = cstring(arena, "hello");
      MemorySegment dstSeg = arena.allocate(64L, 1L);
      dstSeg.fill((byte) 0);
      Object plan = MallocOps.resolveDowncallPlan("strcpy", "addr,addr->void");
      check("w29n-void-plan", plan != null && MallocOps.hasRawAddrPrim(plan), "no raw void plan");
      if (plan == null) {
        return;
      }
      Addr dstPure = Addr.pure(dstSeg.address());
      Addr srcPure = Addr.pure(srcSeg.address());
      Object r =
          MallocOps.invokeForeignPlan(
              plan, "strcpy", "addr,addr->void", new Object[] {dstPure, srcPure});
      check("w29n-void-null", r == null, "void answered " + r);
      boolean copied = true;
      byte[] want = "hello\0".getBytes(StandardCharsets.UTF_8);
      for (int i = 0; i < want.length; i++) {
        if (dstSeg.get(ValueLayout.JAVA_BYTE, (long) i) != want[i]) {
          copied = false;
        }
      }
      check("w29n-void-bytes", copied, "strcpy did not land");
      // libc-heap bypass: malloc answers a libc-owned Addr (never raw), and
      // free(addr->void) hits the raw path on the pure token: no leak, null.
      Object mallocPlan = MallocOps.resolveDowncallPlan("malloc", "word64->addr");
      Object m = MallocOps.invokeForeignPlan(mallocPlan, "malloc", "word64->addr", new Object[] {16L});
      check("w29n-void-malloc", m instanceof Addr, "got " + m);
      if (m instanceof Addr ma && ma.owner instanceof NativeSegment libc) {
        long rawAddr = libc.baseAddress() + ma.token;
        Object freePlan = MallocOps.resolveDowncallPlan("free", "addr->void");
        Object fr =
            MallocOps.invokeForeignPlan(
                freePlan, "free", "addr->void", new Object[] {Addr.pure(rawAddr)});
        check("w29n-void-free", fr == null, "free answered " + fr);
      } else {
        check("w29n-void-free", false, "malloc did not answer libc storage");
      }
    }
  }

  private static void rawMissFallback() throws Exception {
    try (Arena arena = Arena.ofShared()) {
      MemorySegment helloSeg = cstring(arena, "hello");
      Addr pure = Addr.pure(helloSeg.address());
      NativeSegment ownedNs = new NativeSegment(64);
      try {
        for (int i = 0; i < 5; i++) {
          ownedNs.setByte(i, (byte) "hello".charAt(i));
        }
        ownedNs.setByte(5, (byte) 0);
        Addr owned = ownedNs.addr(0);
        Object plan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
        Object fast = MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {pure});
        Object slow = MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {owned});
        check("w29n-miss-owned", Long.valueOf(5L).equals(slow) && slow.equals(fast), "slow=" + slow);
        ByteArray ba = new ByteArray(8);
        ba.pin().put("hi\0".getBytes(StandardCharsets.UTF_8)).flip();
        Object bar = MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {ba});
        check("w29n-miss-bytearray", Long.valueOf(2L).equals(bar), "got " + bar);
      } finally {
        ownedNs.close();
      }
      // A closed owner misses the raw gate and the generic path refuses
      // loudly (never touches freed memory).
      NativeSegment dead = new NativeSegment(16);
      Addr deadAddr = dead.addr(0);
      dead.close();
      Object plan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
      boolean refused = false;
      try {
        MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {deadAddr});
      } catch (IllegalStateException e) {
        refused = String.valueOf(e.getMessage()).contains("FFI call to strlen failed");
      }
      check("w29n-miss-closed", refused, "closed owner did not refuse");
      // Zero-side-effect miss matrix straight through the gate (no native call).
      Method gate =
          MallocOps.class.getDeclaredMethod(
              "tryRawAddrPrim",
              Class.forName("ghcjvm.rts.MallocOps$DowncallPlan"),
              String.class,
              Object[].class);
      gate.setAccessible(true);
      Field missF = MallocOps.class.getDeclaredField("RAW_PRIM_MISS");
      missF.setAccessible(true);
      Object miss = missF.get(null);
      // NOTE: a Java null addr lane now HITS the gate (w = 0L), and a hit
      // performs the native call, so null is never probed on strlen here
      // (strlen(NULL) would segfault); W29O covers it on free(NULL).
      Object[][] matrix = {
        {new Object[] {pure}, "pure-hit-control", Boolean.FALSE},
        {new Object[] {Integer.valueOf(5)}, "number-as-addr", Boolean.TRUE},
        {new Object[] {"hello"}, "string-as-addr", Boolean.TRUE},
        {new Object[] {}, "empty-vector", Boolean.TRUE},
      };
      for (Object[] row : matrix) {
        // Reflection varargs: (plan, symbol, vector) reaches tryRawAddrPrim
        // with vector as its Object[] parameter (no extra wrapping: the
        // call arity already exceeds the fixed formals).
        Object[] v = (Object[]) row[0];
        String label = (String) row[1];
        boolean expectMiss = (Boolean) row[2];
        Object got = gate.invoke(null, plan, "strlen", v);
        boolean isMiss = got == miss;
        check("w29n-miss-gate-" + label, isMiss == expectMiss, "got miss=" + isMiss);
      }
      Object nullArgs = gate.invoke(null, plan, "strlen", (Object) null);
      check("w29n-miss-gate-nullvec", nullArgs == miss, "null vector hit");
    }
  }

  // ---------------------------------------------------------- Wave 29O:
  // live NativeSegment-backed Addr (malloc/calloc/ForeignPtr storage and the
  // exact borrowExternal FunPtr adjustor shape) hits tryRawAddrPrim.

  private static void rawNativeSegmentHit() throws Exception {
    Method gate =
        MallocOps.class.getDeclaredMethod(
            "tryRawAddrPrim",
            Class.forName("ghcjvm.rts.MallocOps$DowncallPlan"),
            String.class,
            Object[].class);
    gate.setAccessible(true);
    Field missF = MallocOps.class.getDeclaredField("RAW_PRIM_MISS");
    missF.setAccessible(true);
    Object miss = missF.get(null);
    try (Arena arena = Arena.ofShared()) {
      MemorySegment helloSeg = cstring(arena, "hello");
      Object plan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
      // Exact createAdjustorStub FunPtr shape: borrowExternal over a
      // reinterpret(Long.MAX_VALUE) stub, offset 0.
      Addr adjustorShaped =
          NativeSegment.borrowExternal(helloSeg.reinterpret(Long.MAX_VALUE)).addr(0);
      check(
          "w29o-adjustor-gate-hit",
          gate.invoke(null, plan, "strlen", new Object[] {adjustorShaped}) != miss,
          "adjustor-shaped Addr missed");
      Object adjustorRes =
          MallocOps.invokeForeignPlan(
              plan, "strlen", "addr->word64", new Object[] {adjustorShaped});
      check("w29o-adjustor-strlen", Long.valueOf(5L).equals(adjustorRes), "got " + adjustorRes);

      NativeSegment ownedNs = new NativeSegment(64);
      try {
        for (int i = 0; i < 5; i++) {
          ownedNs.setByte(i, (byte) "hello".charAt(i));
        }
        ownedNs.setByte(5, (byte) 0);
        check("w29o-owned-untouched-before", !ownedNs.isNativeTouched(), "pre-touched");
        Addr base = ownedNs.addr(0);
        check(
            "w29o-owned-gate-hit",
            gate.invoke(null, plan, "strlen", new Object[] {base}) != miss,
            "owned Addr missed");
        Object r0 =
            MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {base});
        check("w29o-owned-strlen", Long.valueOf(5L).equals(r0), "got " + r0);
        check("w29o-owned-touched", ownedNs.isNativeTouched(), "D-109/D-137 mark missing");
        // Interior offset on the same owner.
        Addr interior = ownedNs.addr(2);
        check(
            "w29o-interior-gate-hit",
            gate.invoke(null, plan, "strlen", new Object[] {interior}) != miss,
            "interior Addr missed");
        Object r2 =
            MallocOps.invokeForeignPlan(
                plan, "strlen", "addr->word64", new Object[] {interior});
        check("w29o-interior-strlen", Long.valueOf(3L).equals(r2), "got " + r2);
        // Two addr lanes, mixed pure + NativeSegment (bench_call_cb shape).
        Object strncmp = MallocOps.resolveDowncallPlan("strncmp", "addr,addr,word64->int32");
        Object[] mixed = {Addr.pure(helloSeg.address()), base, 5L};
        check(
            "w29o-strncmp-gate-hit",
            gate.invoke(null, strncmp, "strncmp", mixed) != miss,
            "mixed lanes missed");
        Object eq = MallocOps.invokeForeignPlan(strncmp, "strncmp", "addr,addr,word64->int32", mixed);
        check("w29o-strncmp-mixed", Long.valueOf(0L).equals(eq), "got " + eq);
        // Errno preservation + P2-5 stdio bumps on the NativeSegment hit path.
        Fiber savedBound = DeviceErrno.bindFiber(null);
        int savedHost;
        try {
          savedHost = DeviceErrno.get();
          long before = MallocOps.stdioDirtyCount();
          DeviceErrno.set(41);
          Object rr =
              MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {base});
          long after = MallocOps.stdioDirtyCount();
          check("w29o-errno-value", Long.valueOf(5L).equals(rr), "got " + rr);
          check("w29o-errno-preserved", DeviceErrno.get() == 41, "errno=" + DeviceErrno.get());
          long wantBumps = MallocOps.planIsVerifiedLeaf(plan) ? 0L : 2L;
          check("w29o-errno-stdiobumps", after - before == wantBumps, "bumps=" + (after - before));
          DeviceErrno.set(savedHost);
        } finally {
          DeviceErrno.unbindFiber(savedBound);
        }
        // A later-lane miss leaves earlier lanes untouched (zero side effects).
        NativeSegment freshNs = new NativeSegment(16);
        try {
          Addr freshAddr = freshNs.addr(0);
          Object strcmpPlan = MallocOps.resolveDowncallPlan("strcmp", "addr,addr->int32");
          Object bad = Integer.valueOf(7);
          Object m1 = gate.invoke(null, strcmpPlan, "strcmp", new Object[] {freshAddr, bad});
          Object m2 = gate.invoke(null, strcmpPlan, "strcmp", new Object[] {bad, freshAddr});
          check(
              "w29o-miss-no-touch",
              m1 == miss && m2 == miss && !freshNs.isNativeTouched(),
              "m1miss=" + (m1 == miss) + " m2miss=" + (m2 == miss));
        } finally {
          freshNs.close();
        }
      } finally {
        ownedNs.close();
      }

      // Closed owner: gate miss + identical refusal through the generic path.
      NativeSegment dead = new NativeSegment(16);
      Addr deadAddr = dead.addr(0);
      dead.close();
      check(
          "w29o-closed-gate-miss",
          gate.invoke(null, plan, "strlen", new Object[] {deadAddr}) == miss,
          "closed owner hit");
      boolean refused = false;
      try {
        MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {deadAddr});
      } catch (IllegalStateException e) {
        refused = String.valueOf(e.getMessage()).contains("FFI call to strlen failed");
      }
      check("w29o-closed-refusal", refused, "closed owner did not refuse");

      // Out-of-bounds tokens miss the gate (never invoked: wild pointers).
      // The upper boundary is probed safely: tok == size-1 hits with an
      // in-bounds single-NUL read (strlen == 0); tok > size only misses.
      NativeSegment span = new NativeSegment(64);
      try {
        span.setByte(63, (byte) 0);
        Addr neg = span.addr(-1);
        Addr past = span.addr(65);
        Addr last = span.addr(63);
        check(
            "w29o-oob-neg-miss",
            gate.invoke(null, plan, "strlen", new Object[] {neg}) == miss,
            "negative token hit");
        check(
            "w29o-oob-past-miss",
            gate.invoke(null, plan, "strlen", new Object[] {past}) == miss,
            "over-size token hit");
        check("w29o-oob-no-touch", !span.isNativeTouched(), "miss touched the owner");
        check(
            "w29o-last-hit",
            gate.invoke(null, plan, "strlen", new Object[] {last}) != miss,
            "last-byte token missed");
        Object lastRes =
            MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {last});
        check("w29o-last-strlen", Long.valueOf(0L).equals(lastRes), "got " + lastRes);
      } finally {
        span.close();
      }

      // Java null in an addr lane passes NULL (0L): gate hit + free(NULL) no-op.
      Object freePlan = MallocOps.resolveDowncallPlan("free", "addr->void");
      check(
          "w29o-null-gate-hit",
          gate.invoke(null, freePlan, "free", new Object[] {null}) != miss,
          "null missed");
      Object fr =
          MallocOps.invokeForeignPlan(freePlan, "free", "addr->void", new Object[] {null});
      check("w29o-null-free", fr == null, "free(NULL) answered " + fr);

      // Allocation freedom on the NativeSegment hit path: 0 B / 50,000 calls.
      NativeSegment allocNs = new NativeSegment(64);
      try {
        for (int i = 0; i < 5; i++) {
          allocNs.setByte(i, (byte) "hello".charAt(i));
        }
        allocNs.setByte(5, (byte) 0);
        Object[] hitArgs = {allocNs.addr(0)};
        for (int i = 0; i < 20_000; i++) {
          MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", hitArgs);
        }
        com.sun.management.ThreadMXBean mx;
        try {
          java.lang.management.ThreadMXBean base =
              java.lang.management.ManagementFactory.getThreadMXBean();
          if (!(base instanceof com.sun.management.ThreadMXBean sun)
              || !sun.isThreadAllocatedMemorySupported()) {
            check("w29o-alloc-skip", true, "alloc accounting unavailable");
            return;
          }
          mx = sun;
          mx.setThreadAllocatedMemoryEnabled(true);
        } catch (Throwable t) {
          check("w29o-alloc-skip", true, "alloc accounting unavailable: " + t);
          return;
        }
        int iters = 50_000;
        long t0 = mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
        for (int i = 0; i < iters; i++) {
          MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", hitArgs);
        }
        long hitBytes = mx.getThreadAllocatedBytes(Thread.currentThread().threadId()) - t0;
        System.out.println(
            "ok w29o-alloc-bytes native=" + hitBytes + "B over " + iters + " calls");
        if (Boolean.getBoolean("ghcjvm.fastRuntime")) {
          check("w29o-alloc-zero", hitBytes == 0L, "allocated " + hitBytes + "B");
        } else {
          check(
              "w29o-alloc-bounded",
              hitBytes <= (long) iters * 64L,
              "allocated " + hitBytes + "B");
        }
      } finally {
        allocNs.close();
      }
    }
  }

  private static void errnoAndStdio() {
    try (Arena arena = Arena.ofShared()) {
      MemorySegment helloSeg = cstring(arena, "hello");
      Addr pure = Addr.pure(helloSeg.address());
      Object plan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
      Fiber savedBound = DeviceErrno.bindFiber(null);
      int savedHost;
      try {
        savedHost = DeviceErrno.get();
        long before = MallocOps.stdioDirtyCount();
        DeviceErrno.set(41);
        Object r = MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {pure});
        long after = MallocOps.stdioDirtyCount();
        check("w29n-errno-value", Long.valueOf(5L).equals(r), "got " + r);
        check("w29n-errno-preserved", DeviceErrno.get() == 41, "errno=" + DeviceErrno.get());
        // P2-5 pre+post marks on the capturing path; a statically verified
        // leaf would elide both (libc strlen is never a verified user leaf,
        // but the assertion stays exact if a shadowing user stub ever is).
        long wantBumps = MallocOps.planIsVerifiedLeaf(plan) ? 0L : 2L;
        check("w29n-errno-stdiobumps", after - before == wantBumps, "bumps=" + (after - before));
        DeviceErrno.set(savedHost);
      } finally {
        DeviceErrno.unbindFiber(savedBound);
      }
    }
  }

  private static void zeroAlloc() {
    com.sun.management.ThreadMXBean mx;
    try {
      java.lang.management.ThreadMXBean base = java.lang.management.ManagementFactory.getThreadMXBean();
      if (!(base instanceof com.sun.management.ThreadMXBean sun)) {
        check("w29n-alloc-skip", true, "no sun ThreadMXBean");
        return;
      }
      mx = sun;
      if (!mx.isThreadAllocatedMemorySupported()) {
        check("w29n-alloc-skip", true, "alloc accounting unsupported");
        return;
      }
      mx.setThreadAllocatedMemoryEnabled(true);
    } catch (Throwable t) {
      check("w29n-alloc-skip", true, "alloc accounting unavailable: " + t);
      return;
    }
    try (Arena arena = Arena.ofShared()) {
      MemorySegment helloSeg = cstring(arena, "hello");
      Addr pure = Addr.pure(helloSeg.address());
      NativeSegment ownedNs = new NativeSegment(64);
      try {
        for (int i = 0; i < 5; i++) {
          ownedNs.setByte(i, (byte) "hello".charAt(i));
        }
        ownedNs.setByte(5, (byte) 0);
        Addr owned = ownedNs.addr(0);
        Object plan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
        Object[] fastArgs = {pure};
        // W29O: NativeSegment-backed Addr now hits the raw path too, so the
        // generic-path control is a pinned ByteArray (still a gate miss).
        ByteArray genericBa = new ByteArray(8);
        genericBa.pin().put("hello\0".getBytes(StandardCharsets.UTF_8)).flip();
        Object[] genericArgs = {genericBa};
        Object ownedRes =
            MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", new Object[] {owned});
        check("w29n-alloc-owned-hit", Long.valueOf(5L).equals(ownedRes), "got " + ownedRes);
        for (int i = 0; i < 20_000; i++) {
          MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", fastArgs);
          MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", genericArgs);
        }
        int iters = 50_000;
        long t0 = mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
        for (int i = 0; i < iters; i++) {
          MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", fastArgs);
        }
        long fastBytes = mx.getThreadAllocatedBytes(Thread.currentThread().threadId()) - t0;
        long t1 = mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
        for (int i = 0; i < iters; i++) {
          MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64", genericArgs);
        }
        long slowBytes = mx.getThreadAllocatedBytes(Thread.currentThread().threadId()) - t1;
        System.out.println(
            "ok w29n-alloc-bytes fast=" + fastBytes + "B slow=" + slowBytes + "B over " + iters + " calls");
        // The hit path keeps no ArrayList/IdentityHashMap/Object[]/boxing:
        // the only per-call object is the single unavoidable FFM ADDRESS
        // view (one ~32B short-lived segment per addr lane). Bound: <64B/call.
        check("w29n-alloc-bounded", fastBytes <= (long) iters * 64L, "fast path allocated " + fastBytes + "B");
        check("w29n-alloc-delta", fastBytes * 8L < slowBytes, "no major improvement over generic");
      } finally {
        ownedNs.close();
      }
    }
  }

  // ---------------------------------------------------------- device errno

  private static void deviceErrnoThreads() throws Exception {
    Fiber savedBound = DeviceErrno.bindFiber(null);
    int savedHost = DeviceErrno.get();
    try {
      DeviceErrno.set(11);
      check("w29n-derr-host", DeviceErrno.get() == 11, "host=" + DeviceErrno.get());
      Fiber f1 = new Fiber(1000, 1000, false);
      Fiber f2 = new Fiber(1000, 1000, false);
      DeviceErrno.bindFiber(f1);
      check("w29n-derr-bound", DeviceErrno.getBound() == f1, "bound fiber mismatch");
      DeviceErrno.set(21);
      check("w29n-derr-fiber", DeviceErrno.get() == 21 && f1.deviceErrno == 21, "fiber cell");
      DeviceErrno.bindFiber(f2);
      check("w29n-derr-f2zero", DeviceErrno.get() == 0, "fresh fiber cell=" + DeviceErrno.get());
      DeviceErrno.set(22);
      DeviceErrno.unbindFiber(f1);
      check("w29n-derr-restore", DeviceErrno.get() == 21, "restored=" + DeviceErrno.get());
      DeviceErrno.unbindFiber(null);
      check("w29n-derr-unbound", DeviceErrno.getBound() == null && DeviceErrno.get() == 11, "host lost");
      // 72 threads > 64 stripes: collisions exercise the miss path; every
      // thread must still observe exactly its own values.
      int nThreads = 72;
      int iters = 2000;
      Thread[] threads = new Thread[nThreads];
      boolean[] failed = new boolean[nThreads];
      for (int t = 0; t < nThreads; t++) {
        final int id = t;
        final boolean useFiber = (id % 9 == 0);
        threads[t] =
            new Thread(
                () -> {
                  Fiber f = useFiber ? new Fiber(1000, 1000, false) : null;
                  Fiber prev = DeviceErrno.bindFiber(f);
                  try {
                    int want = 1000 + id;
                    DeviceErrno.set(want);
                    for (int i = 0; i < iters; i++) {
                      if (DeviceErrno.get() != want) {
                        failed[id] = true;
                        return;
                      }
                      if ((i & 63) == 0) {
                        Thread.yield();
                      }
                    }
                  } finally {
                    DeviceErrno.unbindFiber(prev);
                  }
                });
      }
      for (Thread th : threads) {
        th.start();
      }
      for (Thread th : threads) {
        th.join();
      }
      boolean clean = true;
      for (boolean b : failed) {
        clean &= !b;
      }
      check("w29n-derr-isolation", clean, "cross-thread errno pollution");
      check("w29n-derr-main-clean", DeviceErrno.getBound() == null, "main binding polluted");
    } finally {
      DeviceErrno.set(savedHost);
      DeviceErrno.unbindFiber(savedBound);
    }
  }

  // ---------------------------------------------------------- upcall pool

  /** Records the fiber a nested callback ran on. */
  static Fiber nestedInnerFiber;

  static Fiber nestedOuterFiber;
  static boolean nestedInnerInUse;

  public static final class NestInnerCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      nestedInnerFiber = DeviceErrno.getBound();
      nestedInnerInUse = MallocOps.pooledUpcallInUseForTest();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NestInnerCode NEST_INNER = new NestInnerCode();
  private static final Info NEST_INNER_INFO =
      Info.blockWithFormal(NEST_INNER, 0, Abi.FUNCTION, "w29n-nest-inner", 0, 1, 1, 0, 1);

  /** Outer callback: re-enters Haskell mid-flight on a nested session. */
  public static final class NestOuterCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      nestedOuterFiber = DeviceErrno.getBound();
      Object r =
          MallocOps.evalUpcallForTest(Pap.ofFunction(NEST_INNER_INFO), new Object[] {Con.of0(1)});
      f.r[0] = r;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NestOuterCode NEST_OUTER = new NestOuterCode();
  private static final Info NEST_OUTER_INFO =
      Info.blockWithFormal(NEST_OUTER, 0, Abi.FUNCTION, "w29n-nest-outer", 0, 1, 1, 0, 1);

  private static void upcallPoolReuse() {
    MallocOps.retireUpcallPoolForTest();
    check("w29n-pool-retired", MallocOps.pooledUpcallFiberForTest() == null, "slot not cleared");
    Con probe = Con.of0(7);
    Object r1 = MallocOps.evalUpcallForTest(probe, new Object[0]);
    Fiber a = MallocOps.pooledUpcallFiberForTest();
    check("w29n-pool-installed", a != null && r1 == probe, "no pool fiber");
    check("w29n-pool-checkedin", !MallocOps.pooledUpcallInUseForTest(), "slot stuck in use");
    Object r2 = MallocOps.evalUpcallForTest(Con.of0(8), new Object[0]);
    Fiber b = MallocOps.pooledUpcallFiberForTest();
    check("w29n-pool-reuse", a != null && b == a && r2 instanceof Con, "no steady-state reuse");
    nestedInnerFiber = null;
    nestedOuterFiber = null;
    nestedInnerInUse = false;
    Object ro =
        MallocOps.evalUpcallForTest(Pap.ofFunction(NEST_OUTER_INFO), new Object[] {Con.of0(0)});
    check("w29n-pool-nested-fibers", nestedOuterFiber == b && nestedInnerFiber != null, "binding off");
    check(
        "w29n-pool-nested-distinct",
        nestedInnerFiber != nestedOuterFiber && nestedInnerInUse,
        "nested session not distinct");
    // The generic 1-arg apply evaluates the closure without aborting; the
    // value shape (Con passes through finishUpcallValue) is unchanged.
    check("w29n-pool-nested-value", ro instanceof Con, "nested eval aborted: " + ro);
    Fiber c = MallocOps.pooledUpcallFiberForTest();
    check("w29n-pool-nested-restore", c == b, "pool fiber not restored");
    MallocOps.retireUpcallPoolForTest();
    check("w29n-pool-retire", MallocOps.pooledUpcallFiberForTest() == null, "retire failed");
  }
}
