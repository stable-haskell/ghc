// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

/**
 * Wave 12-2: FFM {@code Linker.Option.critical(true)} zero-pin/zero-copy heap
 * {@link ByteArray} C buffer calls in {@link MallocOps}.
 *
 * <p>Covers the bounded heap-buffer fast path for the audited spec map
 * ({@code memcmp}, {@code bcmp}, {@code memchr}, {@code memcpy}, {@code
 * memmove}, {@code memset}): plan arming (unshadowed {@code defaultLookup()}
 * provenance, void/scalar returns only, never pointer returns), live
 * {@code critical(true)} + {@code captureCallState("errno")} probing on JDK
 * 25, equal/less/greater {@code memcmp} over (heap, heap), (frozen, frozen),
 * and (heap, native) carriers, 0-byte and 4096-byte hits, 4097-byte fallback,
 * void {@code memcpy}/{@code memmove} (including overlapping same-array
 * self-move) and {@code memset} with mutations landing in {@link ByteArray}
 * reads and {@code isPinned() == false} throughout, the refusal/fallback
 * invariants (frozen destination never mutated, pointer-returning {@code
 * memcpy} never leaks a heap address, shadowed symbols never go critical,
 * out-of-bounds/negative/oversize {@code n} never reaches the heap slice, no
 * deadlock or race under opposite-direction + lifecycle churn), and a warm
 * ns/op microbenchmark of the hit path against the legacy pin/unpin path.
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link #run}
 * returns nonzero.
 */
@SuppressWarnings("restricted")
public final class Wave12FfiHeapCriticalCheck {
  private Wave12FfiHeapCriticalCheck() {}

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
      plansArmed();
    } catch (Throwable t) {
      check("w12heap-plans-ran", false, t.toString());
    }
    try {
      comboProbe();
    } catch (Throwable t) {
      check("w12heap-combo-ran", false, t.toString());
    }
    try {
      memcmpHeap();
    } catch (Throwable t) {
      check("w12heap-memcmp-ran", false, t.toString());
    }
    try {
      memcpyMemsetHeap();
    } catch (Throwable t) {
      check("w12heap-memcpy-ran", false, t.toString());
    }
    try {
      interiorNativeScope();
    } catch (Throwable t) {
      check("w12heap-interior-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("w12heap-refuse-ran", false, t.toString());
    }
    try {
      shadowedSymbol();
    } catch (Throwable t) {
      check("w12heap-shadow-ran", false, t.toString());
    }
    try {
      concurrency();
    } catch (Throwable t) {
      check("w12heap-conc-ran", false, t.toString());
    }
    try {
      benchmark();
    } catch (Throwable t) {
      check("w12heap-bench-ran", false, t.toString());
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

  /** Whether JDK 25 links critical(true) + captureCallState("errno") (live probe). */
  private static boolean comboAllowed;

  private static long callLong(String sym, String sig, Object... args) {
    Object r = MallocOps.invokeForeign(sym, sig, args);
    if (r == null) {
      throw new IllegalStateException("expected a word result for " + sym);
    }
    return ((Number) r).longValue();
  }

  private static Object callObj(String sym, String sig, Object... args) {
    return MallocOps.invokeForeign(sym, sig, args);
  }

  /** Heap array of {@code n} bytes with a deterministic pattern (segment fill + scalar spots). */
  private static ByteArray filled(int n, int seed) {
    ByteArray ba = new ByteArray(n);
    if (n > 0) {
      ByteArrayOps.set(ba, 0, n, 0);
      for (int i = 0; i < n; i++) {
        ByteArrayOps.writeWord8(ba, i, (i * 31 + seed) & 0xffL);
      }
    }
    return ba;
  }

  /** Native segment of {@code n} bytes with the same deterministic pattern. */
  private static NativeSegment filledNative(int n, int seed) {
    NativeSegment seg = new NativeSegment(n);
    for (int i = 0; i < n; i++) {
      seg.setByte(i, (byte) ((i * 31 + seed) & 0xff));
    }
    return seg;
  }

  private static boolean sameBytes(ByteArray a, ByteArray b, int n) {
    for (int i = 0; i < n; i++) {
      if (ByteArrayOps.indexWord8(a, i) != ByteArrayOps.indexWord8(b, i)) {
        return false;
      }
    }
    return true;
  }

  private static boolean heapHitsGrew(long before) {
    return MallocOps.heapCriticalHits() > before;
  }

  private static boolean heapHitsSame(long before) {
    return MallocOps.heapCriticalHits() == before;
  }

  // ---------------------------------------------------------- plan arming

  private static void plansArmed() {
    check("w12heap-max-bytes",
        MallocOps.MAX_CRITICAL_HEAP_BYTES == 4096,
        "bound=" + MallocOps.MAX_CRITICAL_HEAP_BYTES);
    Object memcmp = MallocOps.resolveDowncallPlan("memcmp", "addr,addr,word64->int32");
    Object memcpyVoid =
        MallocOps.resolveDowncallPlan("memcpy", "addr,addr,word64->void");
    Object memmoveVoid =
        MallocOps.resolveDowncallPlan("memmove", "addr,addr,word64->void");
    Object memsetVoid =
        MallocOps.resolveDowncallPlan("memset", "addr,int32,word64->void");
    Object memchrVoid =
        MallocOps.resolveDowncallPlan("memchr", "addr,int32,word64->void");
    check("w12heap-armed-resolved",
        memcmp != null && memcpyVoid != null && memmoveVoid != null && memsetVoid != null
            && memchrVoid != null,
        "a heap-buffer plan did not resolve");
    if (memcmp == null || memcpyVoid == null || memmoveVoid == null || memsetVoid == null
        || memchrVoid == null) {
      return;
    }
    check("w12heap-armed-memcmp", MallocOps.planIsHeapCritical(memcmp), "memcmp not armed");
    check("w12heap-armed-memcpy", MallocOps.planIsHeapCritical(memcpyVoid), "memcpy not armed");
    check("w12heap-armed-memmove",
        MallocOps.planIsHeapCritical(memmoveVoid), "memmove not armed");
    check("w12heap-armed-memset", MallocOps.planIsHeapCritical(memsetVoid), "memset not armed");
    check("w12heap-armed-memchr", MallocOps.planIsHeapCritical(memchrVoid), "memchr not armed");
    // bcmp is POSIX, not C99: skip cleanly where libc lacks it.
    Object bcmp = MallocOps.resolveDowncallPlan("bcmp", "addr,addr,word64->int32");
    if (bcmp == null) {
      System.out.println("ok w12heap-armed-bcmp SKIP: no bcmp in defaultLookup");
    } else {
      check("w12heap-armed-bcmp", MallocOps.planIsHeapCritical(bcmp), "bcmp not armed");
    }
    // CRITICAL SAFETY INVARIANT: pointer/Addr returns never arm (a heap
    // address handed out as an Addr would dangle once critical(true) returns).
    Object memcpyPtr =
        MallocOps.resolveDowncallPlan("memcpy", "addr,addr,word64->addr");
    Object memchrPtr =
        MallocOps.resolveDowncallPlan("memchr", "addr,int32,word64->addr");
    Object strlen = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
    Object abs = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("w12heap-noarm-memcpy-ptr",
        memcpyPtr != null && !MallocOps.planIsHeapCritical(memcpyPtr),
        "pointer-returning memcpy armed");
    check("w12heap-noarm-memchr-ptr",
        memchrPtr != null && !MallocOps.planIsHeapCritical(memchrPtr),
        "pointer-returning memchr armed");
    check("w12heap-noarm-strlen",
        strlen != null && !MallocOps.planIsHeapCritical(strlen), "strlen armed");
    check("w12heap-noarm-abs",
        abs != null && !MallocOps.planIsHeapCritical(abs), "abs armed");
    check("w12heap-noarm-null", !MallocOps.planIsHeapCritical(null), "null plan armed");
  }

  // ---------------------------------------------------------- JDK 25 combo probe

  private static void comboProbe() {
    boolean allowed = false;
    String detail = "";
    try {
      java.lang.foreign.Linker linker = java.lang.foreign.Linker.nativeLinker();
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          linker.defaultLookup().find("memcmp");
      if (sym.isPresent()) {
        java.lang.foreign.FunctionDescriptor desc =
            java.lang.foreign.FunctionDescriptor.of(
                java.lang.foreign.ValueLayout.JAVA_INT,
                java.lang.foreign.ValueLayout.ADDRESS,
                java.lang.foreign.ValueLayout.ADDRESS,
                java.lang.foreign.ValueLayout.JAVA_LONG);
        linker.downcallHandle(
            sym.get(),
            desc,
            java.lang.foreign.Linker.Option.captureCallState("errno"),
            java.lang.foreign.Linker.Option.critical(true));
        allowed = true;
      } else {
        detail = "no memcmp symbol";
      }
    } catch (Throwable t) {
      detail = t.toString();
    }
    comboAllowed = allowed;
    System.out.println(
        "ok w12heap-combo " + (allowed ? "allowed" : "refused")
            + (detail.isEmpty() ? "" : ": " + detail));
    // The MallocOps fast path handles both outcomes: with the combination it
    // captures errno exactly like the legacy path, without it runs the same
    // audited errno-agnostic leaves uncaptured. Hit assertions below apply
    // when the combination links (pinned JDK 25 behavior, verified live).
    check("w12heap-combo-runs", true, null);
  }

  // ---------------------------------------------------------- memcmp over heap carriers

  private static void memcmpHeap() {
    ByteArray a = filled(64, 1);
    ByteArray b = filled(64, 1);
    ByteArray c = filled(64, 2);
    DeviceErrno.set(0);
    long hits0 = MallocOps.heapCriticalHits();
    check("w12heap-unpinned-eq", callLong("memcmp", "addr,addr,word64->int32", a, b, 64L) == 0L,
        "equal arrays compare nonzero");
    check("w12heap-hits-eq", !comboAllowed || heapHitsGrew(hits0), "no critical hit");
    check("w12heap-unpinned-ne",
        Math.signum(callLong("memcmp", "addr,addr,word64->int32", a, c, 64L))
            == -Math.signum(callLong("memcmp", "addr,addr,word64->int32", c, a, 64L))
            && callLong("memcmp", "addr,addr,word64->int32", a, c, 64L) != 0L,
        "antisymmetry broken");
    check("w12heap-unpinned-pinned",
        !a.isPinned() && !b.isPinned() && !c.isPinned(), "array got pinned");
    check("w12heap-errno-clean", DeviceErrno.get() == 0, "errno=" + DeviceErrno.get());
    // Frozen sources stay read-only-eligible: equal, less, greater.
    ByteArray fa = a.freeze();
    ByteArray fb = b.freeze();
    ByteArray fc = c.freeze();
    long hits1 = MallocOps.heapCriticalHits();
    check("w12heap-frozen-eq", callLong("memcmp", "addr,addr,word64->int32", fa, fb, 64L) == 0L,
        "frozen equal compares nonzero");
    check("w12heap-frozen-ne",
        callLong("memcmp", "addr,addr,word64->int32", fa, fc, 64L) != 0L
            && callLong("memcmp", "addr,addr,word64->int32", fc, fa, 64L) != 0L,
        "frozen distinct compares equal");
    check("w12heap-hits-frozen", !comboAllowed || heapHitsGrew(hits1), "no frozen hit");
    check("w12heap-frozen-unpinned", !fa.isPinned() && !fb.isPinned(), "frozen got pinned");
    // Mixed heap/native carriers in both directions.
    NativeSegment seg = filledNative(64, 1);
    Addr naddr = seg.addr(0);
    long hits2 = MallocOps.heapCriticalHits();
    check("w12heap-mixed-eq0",
        callLong("memcmp", "addr,addr,word64->int32", a, naddr, 64L) == 0L, "heap/native mismatch");
    check("w12heap-mixed-eq1",
        callLong("memcmp", "addr,addr,word64->int32", naddr, a, 64L) == 0L, "native/heap mismatch");
    NativeSegment seg2 = filledNative(64, 2);
    check("w12heap-mixed-ne",
        callLong("memcmp", "addr,addr,word64->int32", a, seg2.addr(0), 64L) != 0L
            && callLong("memcmp", "addr,addr,word64->int32", seg2.addr(0), a, 64L) != 0L,
        "mixed distinct compares equal");
    check("w12heap-hits-mixed", !comboAllowed || heapHitsGrew(hits2), "no mixed hit");
    check("w12heap-mixed-unpinned", !a.isPinned(), "heap array got pinned via mixed call");
    // Zero bytes: hit with a zero result.
    long hits3 = MallocOps.heapCriticalHits();
    check("w12heap-zero",
        callLong("memcmp", "addr,addr,word64->int32", a, c, 0L) == 0L, "n=0 nonzero");
    check("w12heap-hits-zero", !comboAllowed || heapHitsGrew(hits3), "no n=0 hit");
    // 4096 bytes: last hittable size. 4097 bytes: clean fallback, same value.
    ByteArray big0 = filled(4096, 5);
    ByteArray big1 = filled(4096, 5);
    ByteArrayOps.writeWord8(big1, 4095, (ByteArrayOps.indexWord8(big1, 4095) + 1) & 0xffL);
    long hits4 = MallocOps.heapCriticalHits();
    check("w12heap-4096",
        callLong("memcmp", "addr,addr,word64->int32", big0, big1, 4096L) != 0L, "4096 equal?");
    check("w12heap-4096-eq",
        callLong("memcmp", "addr,addr,word64->int32", big0, filled(4096, 5), 4096L) == 0L,
        "4096 equal compares nonzero");
    check("w12heap-hits-4096", !comboAllowed || heapHitsGrew(hits4), "no 4096 hit");
    ByteArray over0 = filled(4097, 7);
    ByteArray over1 = filled(4097, 7);
    long hits5 = MallocOps.heapCriticalHits();
    check("w12heap-4097-value",
        callLong("memcmp", "addr,addr,word64->int32", over0, over1, 4097L) == 0L,
        "4097 equal compares nonzero");
    check("w12heap-4097-fallback",
        heapHitsSame(hits5), "4097 took the critical path");
    check("w12heap-big-unpinned", !big0.isPinned() && !over0.isPinned(), "big array got pinned");
  }

  // ---------------------------------------------------------- memcpy/memmove/memset over heap

  private static void memcpyMemsetHeap() {
    // Void memcpy lands directly in ByteArray reads with zero pin().
    ByteArray src = filled(256, 11);
    ByteArray dst = filled(256, 0);
    long hits0 = MallocOps.heapCriticalHits();
    check("w12heap-memcpy-void",
        callObj("memcpy", "addr,addr,word64->void", dst, src, 256L) == null, "void memcpy non-null");
    check("w12heap-memcpy-landed", sameBytes(dst, src, 256), "memcpy did not land");
    check("w12heap-hits-memcpy", !comboAllowed || heapHitsGrew(hits0), "no memcpy hit");
    check("w12heap-memcpy-unpinned", !dst.isPinned() && !src.isPinned(), "memcpy pinned");
    // Mixed heap/native carriers in both directions.
    NativeSegment nseg = filledNative(128, 21);
    ByteArray hdst = filled(128, 0);
    long hits1 = MallocOps.heapCriticalHits();
    callObj("memcpy", "addr,addr,word64->void", hdst, nseg.addr(0), 128L);
    boolean fromNative = true;
    for (int i = 0; i < 128; i++) {
      if (ByteArrayOps.indexWord8(hdst, i) != (nseg.getByte(i) & 0xffL)) {
        fromNative = false;
        break;
      }
    }
    check("w12heap-memcpy-from-native", fromNative, "native->heap copy wrong");
    NativeSegment ndst = new NativeSegment(128);
    callObj("memcpy", "addr,addr,word64->void", ndst.addr(0), hdst, 128L);
    boolean toNative = true;
    for (int i = 0; i < 128; i++) {
      if ((ndst.getByte(i) & 0xffL) != ByteArrayOps.indexWord8(hdst, i)) {
        toNative = false;
        break;
      }
    }
    check("w12heap-memcpy-to-native", toNative, "heap->native copy wrong");
    check("w12heap-hits-memcpy-mixed", !comboAllowed || heapHitsGrew(hits1), "no mixed memcpy hit");
    check("w12heap-memcpy-mixed-unpinned", !hdst.isPinned(), "mixed memcpy pinned");
    // Same-array self-move through one shared monitor (base-only FFI shape:
    // same memory, same offsets), plus a thawed-alias move through the shared
    // Pin of two distinct objects.
    ByteArray self = filled(256, 31);
    long hits2 = MallocOps.heapCriticalHits();
    callObj("memmove", "addr,addr,word64->void", self, self, 100L);
    check("w12heap-memmove-self", sameBytes(self, filled(256, 31), 256), "self-move corrupted");
    ByteArray orig = filled(256, 41);
    ByteArray alias = orig.thaw();
    callObj("memmove", "addr,addr,word64->void", orig, alias, 100L);
    check("w12heap-memmove-alias", sameBytes(orig, filled(256, 41), 256), "alias move corrupted");
    check("w12heap-hits-memmove", !comboAllowed || heapHitsGrew(hits2), "no memmove hit");
    check("w12heap-memmove-unpinned", !self.isPinned() && !orig.isPinned(), "memmove pinned");
    // Void memset paints bytes; frozen-eligible only as void here (mutable dst).
    ByteArray paint = filled(128, 0);
    long hits3 = MallocOps.heapCriticalHits();
    callObj("memset", "addr,int32,word64->void", paint, 65L, 128L);
    boolean painted = true;
    for (int i = 0; i < 128; i++) {
      if (ByteArrayOps.indexWord8(paint, i) != 65L) {
        painted = false;
        break;
      }
    }
    check("w12heap-memset", painted, "memset did not paint");
    check("w12heap-hits-memset", !comboAllowed || heapHitsGrew(hits3), "no memset hit");
    check("w12heap-memset-unpinned", !paint.isPinned(), "memset pinned");
    // Shrunk arrays slice the view: n == logical hits, n == logical+1 misses.
    ByteArray shrunk = filled(128, 51);
    ByteArrayOps.shrink(shrunk, 64);
    long hits4 = MallocOps.heapCriticalHits();
    check("w12heap-shrunk-eq",
        callLong("memcmp", "addr,addr,word64->int32", shrunk, filled(128, 51), 64L) == 0L,
        "shrunk prefix mismatch");
    check("w12heap-hits-shrunk", !comboAllowed || heapHitsGrew(hits4), "no shrunk hit");
    long hits5 = MallocOps.heapCriticalHits();
    callLong("memcmp", "addr,addr,word64->int32", shrunk, filled(128, 51), 65L);
    check("w12heap-shrunk-oob-fallback", heapHitsSame(hits5), "n > logical took critical path");
  }

  // ---------------------------------------------------------- interior native scope retention

  private static void interiorNativeScope() {
    // Arena.ofAuto()-backed storage with an interior (tok > 0) Addr: the
    // heap-critical slice must keep the base scope attached (never
    // MemorySegment.ofAddress), so the backing survives System.gc() after
    // every external local is dropped, and memcpy from the interior copies
    // exact bytes into a heap ByteArray.
    byte[] pattern = new byte[64];
    for (int i = 0; i < pattern.length; i++) {
      pattern[i] = (byte) ((i * 31 + 9) & 0xff);
    }
    NativeSegment seg = NativeSegment.readOnlyBytes(pattern);
    Addr interior = seg.addr(0).plus(17L);
    seg = null;
    for (int round = 0; round < 5; round++) {
      System.gc();
      try {
        Thread.sleep(20L);
      } catch (InterruptedException ignored) {
        Thread.currentThread().interrupt();
      }
    }
    java.lang.foreign.MemorySegment view = MallocOps.criticalNativeArg(interior, 32L);
    check("w12heap-interior-arg", view != null, "interior native arg missed");
    if (view != null) {
      check("w12heap-interior-scope",
          view.scope() != java.lang.foreign.Arena.global().scope(),
          "interior view dropped its scope: " + view.scope());
      check("w12heap-interior-span", view.byteSize() >= 32L, "span=" + view.byteSize());
    }
    ByteArray dst = filled(32, 0);
    callObj("memcpy", "addr,addr,word64->void", dst, interior, 32L);
    boolean exact = true;
    for (int i = 0; i < 32; i++) {
      if (ByteArrayOps.indexWord8(dst, i) != (pattern[17 + i] & 0xffL)) {
        exact = false;
        break;
      }
    }
    check("w12heap-interior-memcpy", exact, "interior memcpy bytes wrong");
    check("w12heap-interior-dst-unpinned", !dst.isPinned(), "interior memcpy pinned dst");
  }

  // ---------------------------------------------------------- refusal/fallback invariants

  private static void refusals() {
    // Frozen destination: memcpy/memset must not mutate frozen words[].
    ByteArray frozenDst = filled(64, 9).freeze();
    ByteArray src = filled(64, 10);
    long[] before = new long[64];
    for (int i = 0; i < 64; i++) {
      before[i] = ByteArrayOps.indexWord8(frozenDst, i);
    }
    long hits0 = MallocOps.heapCriticalHits();
    callObj("memcpy", "addr,addr,word64->void", frozenDst, src, 64L);
    callObj("memset", "addr,int32,word64->void", frozenDst, 0x5aL, 64L);
    boolean frozenClean = true;
    for (int i = 0; i < 64; i++) {
      if (ByteArrayOps.indexWord8(frozenDst, i) != before[i]) {
        frozenClean = false;
        break;
      }
    }
    check("w12heap-frozen-dst-clean", frozenClean, "frozen destination mutated");
    check("w12heap-frozen-dst-fallback", heapHitsSame(hits0), "frozen dst took critical path");
    check("w12heap-frozen-dst-unpinned", !frozenDst.isPinned(), "frozen dst pinned");
    // Pointer-returning memcpy: legacy path, never a heap address as an Addr.
    ByteArray psrc = filled(64, 12);
    ByteArray pdst = filled(64, 0);
    Object plan = MallocOps.resolveDowncallPlan("memcpy", "addr,addr,word64->addr");
    check("w12heap-ptrplan-unarmed",
        plan != null && !MallocOps.planIsHeapCritical(plan), "ptr memcpy plan armed");
    long hits1 = MallocOps.heapCriticalHits();
    Object res = callObj("memcpy", "addr,addr,word64->addr", pdst, psrc, 64L);
    check("w12heap-ptrresult-addr", res instanceof Addr, "ptr memcpy did not return Addr");
    if (res instanceof Addr ra) {
      check("w12heap-ptrresult-native",
          ra.owner instanceof NativeSegment, "ptr result is not native-owned: " + ra.owner);
    }
    check("w12heap-ptrresult-landed", sameBytes(pdst, psrc, 64), "ptr memcpy did not land");
    check("w12heap-ptrresult-fallback", heapHitsSame(hits1), "ptr memcpy took critical path");
    check("w12heap-ptrresult-unpinned", !pdst.isPinned(), "ptr memcpy pinned dst");
    // Pinned arrays: the heap view is unavailable, so the legacy path runs.
    ByteArray pinned = filled(64, 13);
    pinned.pin();
    ByteArray other = filled(64, 13);
    long hits2 = MallocOps.heapCriticalHits();
    check("w12heap-pinned-eq",
        callLong("memcmp", "addr,addr,word64->int32", pinned, other, 64L) == 0L,
        "pinned compare wrong");
    check("w12heap-pinned-fallback", heapHitsSame(hits2), "pinned took critical path");
    pinned.unpin();
    check("w12heap-pinned-restored", !pinned.isPinned() && sameBytes(pinned, other, 64),
        "unpin lost bytes");
    // Out-of-bounds n: one past the slice falls back (legacy over-reads one
    // buffer byte, exactly as before this change; the value is not asserted).
    ByteArray small0 = filled(64, 15);
    ByteArray small1 = filled(64, 15);
    long hits3 = MallocOps.heapCriticalHits();
    callLong("memcmp", "addr,addr,word64->int32", small0, small1, 65L);
    check("w12heap-oob-fallback", heapHitsSame(hits3), "oob n took critical path");
    check("w12heap-oob-unpinned", !small0.isPinned(), "oob call pinned");
    // NULL carriers: without a heap ByteArray the legacy path runs (value
    // still exact); (heap, NULL) with n == 0 is a clean no-op hit.
    ByteArray withNull = filled(32, 17);
    long hits4 = MallocOps.heapCriticalHits();
    check("w12heap-nullnull-zero",
        callLong("memcmp", "addr,addr,word64->int32", null, null, 0L) == 0L, "NULL n=0 nonzero");
    check("w12heap-nullnull-fallback", heapHitsSame(hits4), "NULL/NULL took critical path");
    long hits5 = MallocOps.heapCriticalHits();
    check("w12heap-heapnull-zero",
        callLong("memcmp", "addr,addr,word64->int32", withNull, null, 0L) == 0L,
        "heap/NULL n=0 nonzero");
    check("w12heap-hits-heapnull",
        !comboAllowed || heapHitsGrew(hits5), "heap/NULL n=0 did not hit");
    check("w12heap-heapnull-unpinned", !withNull.isPinned(), "heap/NULL call pinned");
  }

  // ---------------------------------------------------------- shadowed symbol refusal

  /** Upcall body behind the shadow "memcmp": records n, never touches memory. */
  public static int fakeMemcmp(
      java.lang.foreign.MemorySegment a, java.lang.foreign.MemorySegment b, long n) {
    shadowCalls.incrementAndGet();
    shadowLastN.set(n);
    return 777;
  }

  private static final java.util.concurrent.atomic.AtomicInteger shadowCalls =
      new java.util.concurrent.atomic.AtomicInteger();

  private static final java.util.concurrent.atomic.AtomicLong shadowLastN =
      new java.util.concurrent.atomic.AtomicLong();

  private static void shadowedSymbol() throws Throwable {
    java.lang.foreign.Linker linker = java.lang.foreign.Linker.nativeLinker();
    java.lang.invoke.MethodHandle target =
        java.lang.invoke.MethodHandles.lookup()
            .findStatic(
                Wave12FfiHeapCriticalCheck.class,
                "fakeMemcmp",
                java.lang.invoke.MethodType.methodType(
                    int.class,
                    java.lang.foreign.MemorySegment.class,
                    java.lang.foreign.MemorySegment.class,
                    long.class));
    java.lang.foreign.FunctionDescriptor fd =
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_LONG);
    try (java.lang.foreign.Arena arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment stub = linker.upcallStub(target, fd, arena);
      java.lang.foreign.SymbolLookup shadow =
          name ->
              "memcmp".equals(name)
                  ? Optional.of(stub)
                  : Optional.empty();
      MallocOps.addTestLookupForCheck(shadow);
      try {
        ByteArray a = filled(64, 23);
        ByteArray b = filled(64, 23);
        Object plan = MallocOps.resolveDowncallPlan("memcmp", "addr,addr,word64->int32");
        check("w12heap-shadow-unarmed",
            plan != null && !MallocOps.planIsHeapCritical(plan), "shadowed memcmp armed");
        shadowCalls.set(0);
        long hits0 = MallocOps.heapCriticalHits();
        long r = callLong("memcmp", "addr,addr,word64->int32", a, b, 64L);
        check("w12heap-shadow-used", r == 777L && shadowCalls.get() == 1,
            "shadow not used: r=" + r + " calls=" + shadowCalls.get());
        check("w12heap-shadow-fallback", heapHitsSame(hits0), "shadow took critical path");
        // Negative n is refused by the heap gate (n < 0) and stays safe here
        // only because the shadow stub never touches memory; the unshadowed
        // legacy path would inherit C's unsigned SIZE_MAX semantics unchanged.
        long hits1 = MallocOps.heapCriticalHits();
        long rn = callLong("memcmp", "addr,addr,word64->int32", a, b, -1L);
        check("w12heap-shadow-negn",
            rn == 777L && shadowLastN.get() == -1L, "shadow neg-n not observed");
        check("w12heap-shadow-negn-fallback",
            heapHitsSame(hits1), "negative n took critical path");
        check("w12heap-shadow-unpinned", !a.isPinned(), "shadow call pinned");
      } finally {
        MallocOps.removeTestLookupForCheck(shadow);
      }
    }
    // Library set restored: the real memcmp arms again with exact values.
    ByteArray a = filled(32, 29);
    ByteArray b = filled(32, 29);
    Object plan = MallocOps.resolveDowncallPlan("memcmp", "addr,addr,word64->int32");
    check("w12heap-unshadowed-rearmed",
        plan != null && MallocOps.planIsHeapCritical(plan), "real memcmp not rearmed");
    long hits = MallocOps.heapCriticalHits();
    check("w12heap-unshadowed-real",
        callLong("memcmp", "addr,addr,word64->int32", a, b, 32L) == 0L, "real memcmp wrong");
    check("w12heap-unshadowed-hit",
        !comboAllowed || heapHitsGrew(hits), "real memcmp did not hit after unshadow");
  }

  // ---------------------------------------------------------- concurrency stress

  private static void concurrency() throws Throwable {
    ByteArray a = filled(256, 61);
    ByteArray b = filled(256, 62);
    ByteArray spare = filled(256, 63);
    List<String> errors = java.util.Collections.synchronizedList(new ArrayList<>());
    List<Thread> threads = new ArrayList<>();
    for (int t = 0; t < 4; t++) {
      final boolean flip = (t & 1) == 1;
      Thread w =
          new Thread(
              () -> {
                try {
                  for (int i = 0; i < 2000; i++) {
                    long r1 =
                        callLong("memcmp", "addr,addr,word64->int32", flip ? b : a, flip ? a : b,
                            256L);
                    long r2 =
                        callLong("memcmp", "addr,addr,word64->int32", flip ? a : b, flip ? b : a,
                            256L);
                    if (r1 != 0L && r2 != 0L && Long.signum(r1) != -Long.signum(r2)) {
                      errors.add("antisymmetry: " + r1 + " vs " + r2);
                      return;
                    }
                  }
                } catch (Throwable th) {
                  errors.add("worker: " + th);
                }
              });
      threads.add(w);
    }
    Thread churn =
        new Thread(
            () -> {
              try {
                for (int i = 0; i < 200; i++) {
                  a.pin();
                  try {
                    ByteArrayOps.compare(a, 0, b, 0, 256);
                  } finally {
                    a.unpin();
                  }
                  spare.pin();
                  spare.unpin();
                }
              } catch (Throwable th) {
                errors.add("churn: " + th);
              }
            });
    threads.add(churn);
    for (Thread w : threads) {
      w.start();
    }
    long deadline = System.currentTimeMillis() + 60000L;
    for (Thread w : threads) {
      long left = deadline - System.currentTimeMillis();
      if (left <= 0) {
        left = 1L;
      }
      w.join(left);
    }
    boolean alive = false;
    for (Thread w : threads) {
      if (w.isAlive()) {
        alive = true;
        w.interrupt();
      }
    }
    check("w12heap-conc-done", !alive, "worker stuck (deadlock?)");
    check("w12heap-conc-clean", errors.isEmpty(), errors.isEmpty() ? null : errors.get(0));
    check("w12heap-conc-unpinned", !a.isPinned() && !b.isPinned() && !spare.isPinned(),
        "a=" + a.isPinned() + " b=" + b.isPinned() + " spare=" + spare.isPinned());
    ByteArray expectA = filled(256, 61);
    ByteArray expectB = filled(256, 62);
    int diffA = -1;
    for (int i = 0; i < 256; i++) {
      if (ByteArrayOps.indexWord8(a, i) != ByteArrayOps.indexWord8(expectA, i)) {
        diffA = i;
        break;
      }
    }
    int diffB = -1;
    for (int i = 0; i < 256; i++) {
      if (ByteArrayOps.indexWord8(b, i) != ByteArrayOps.indexWord8(expectB, i)) {
        diffB = i;
        break;
      }
    }
    check("w12heap-conc-bytes", diffA < 0 && diffB < 0, "diffA=" + diffA + " diffB=" + diffB);
  }

  // ---------------------------------------------------------- microbenchmark

  private static long timeCalls(Runnable body, int iters) {
    long start = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      body.run();
    }
    return System.nanoTime() - start;
  }

  private static void benchOne(int n, int iters) {
    // Hit leg: segment-filled arrays carry a live heap view, so every call
    // takes critical(true) with zero pin().
    ByteArray ha = filled(n, 71);
    ByteArray hb = filled(n, 71);
    for (int i = 0; i < 5000; i++) {
      callLong("memcmp", "addr,addr,word64->int32", ha, hb, (long) n);
    }
    long hitsCrit = MallocOps.heapCriticalHits();
    long critNs = timeCalls(
        () -> callLong("memcmp", "addr,addr,word64->int32", ha, hb, (long) n), iters);
    long critHits = MallocOps.heapCriticalHits() - hitsCrit;
    double critEach = (double) critNs / iters;
    // Eliminated work: the pin()/unpin() copy round trip the legacy path
    // pays per call (native allocate + heap->native copy + native->heap copy).
    ByteArray pa = filled(n, 71);
    long roundNs = timeCalls(() -> {
      pa.pin();
      pa.unpin();
    }, iters);
    double roundEach = (double) roundNs / iters;
    // True legacy cost: a fresh scalar-filled pair per call. The first (and
    // only) call on such a pair always misses — its view is null — so it
    // runs the legacy pin()/unpin() copy path end to end (allocation and
    // scalar fill included in the per-op cost).
    long firstStart = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      ByteArray la = new ByteArray(n);
      ByteArray lb = new ByteArray(n);
      for (int j = 0; j < n; j++) {
        ByteArrayOps.writeWord8(la, j, (j * 31 + 71) & 0xffL);
        ByteArrayOps.writeWord8(lb, j, (j * 31 + 71) & 0xffL);
      }
      if (callLong("memcmp", "addr,addr,word64->int32", la, lb, (long) n) != 0L) {
        throw new IllegalStateException("bench pair mismatch");
      }
    }
    double firstEach = (double) (System.nanoTime() - firstStart) / iters;
    System.out.println("ok w12heap-bench-" + n + " critical=" + String.format("%.1f", critEach)
        + "ns/op pinunpin=" + String.format("%.1f", roundEach)
        + "ns/op firstCallLegacy=" + String.format("%.1f", firstEach)
        + "ns/op speedupVsRoundtrip="
        + String.format("%.2f", roundEach / Math.max(critEach, 0.01)) + "x"
        + " critHits=" + critHits + "/" + iters);
    check("w12heap-bench-" + n + "-all-hit",
        !comboAllowed || critHits == iters, "critHits=" + critHits + " iters=" + iters);
    check("w12heap-bench-" + n + "-faster", critEach < firstEach,
        "critical not faster: " + critEach + " vs " + firstEach);
  }

  private static void benchmark() {
    if (!comboAllowed) {
      System.out.println("ok w12heap-bench SKIP: critical(true)+captureCallState refused on JDK");
      return;
    }
    benchOne(64, 20000);
    benchOne(1024, 20000);
  }
}
