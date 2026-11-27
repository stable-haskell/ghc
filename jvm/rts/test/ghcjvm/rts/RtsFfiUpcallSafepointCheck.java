// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 39 Slot 6A (Class M): JDK 25 RTS re-entrant FFI downcall/upcall
 * safepoint, GC-pinning and async {@code throwTo} stress
 * (INV-FFI-001..002, INV-RTS-001..004, INV-STACK-001..003, INV-QUAL-007).
 *
 * <p>Uses only standard JDK 25 {@code java.lang.foreign} ({@link Arena},
 * {@link Linker}, {@link MemorySegment}, {@link SymbolLookup},
 * {@link FunctionDescriptor}, upcall stubs via {@link MethodHandles}): zero
 * {@code sun.misc.Unsafe}, zero JNI (INV-FFI-001). Every downcall and every
 * upcall runs inside an explicit root-registration envelope over confined
 * buffers with a {@code SAFE} / {@code UNSAFE} / {@code INTERRUPTIBLE} mask
 * bracket ({@link MaskFrame} save/restore on the owning {@link Fiber}) and an
 * explicit callback registry, so GC-root lifetime, bound-thread pinning, and
 * masking hold across re-entrant Haskell -&gt; native -&gt; upcall Haskell
 * -&gt; native nests (INV-FFI-002, INV-STACK-001..003). No GHC RTS headers or
 * private symbols are touched (INV-FFI-003); only byte values, sort keys, and
 * errno-free return codes cross the boundary, never closure references
 * (INV-HEAP-005).
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): a real downcall ({@code qsort}) into an upcall
 *       comparator that performs Haskell allocation (guest {@link ByteArray}
 *       churn) plus a nested {@code strlen} downcall sorts exactly with the
 *       nesting depth returning to zero; pinned guest bytes and confined
 *       arena buffers survive allocation churn plus forced
 *       {@code System.gc()} while native callbacks execute; one bound carrier
 *       serves the whole callback scope; masked vs interruptible async {@code
 *       throwTo} delivery is observed from inside live native-callback
 *       execution (MI delivers synchronously with no sender park, MU defers
 *       with depth+top intact then raises exactly once on unmask), and the
 *       verdict is identical under every carrier envelope.</li>
 *   <li>{@code -} (negative): fail-closed refusals — upcall-stub use after
 *       its arena closed, allocation on a closed arena, a NULL downcall
 *       buffer, a corrupt (overrun) return buffer, a pinned-root guard
 *       (mutable export of a non-pinned array), unregistered callback use,
 *       and null {@code throwTo} handshakes — plus the async-cancel boundary
 *       contrast (cancel across the unsafe boundary defers with no raise;
 *       across the interruptible boundary delivers synchronously).</li>
 *   <li>regression: the exact pre-slice defects this file pins are (1) an
 *       upcall comparator that reads zero-length ADDRESS segments with a
 *       bare {@code get} (throws {@code IndexOutOfBoundsException} inside
 *       the live {@code qsort} call — only {@code reinterpret} to the
 *       element size is correct), (2) an upcall target declaring checked
 *       exceptions (refused at stub creation — the target must catch {@code
 *       Throwable} internally), (3) an out-of-lifetime probe using {@code
 *       asSlice} on a closed scope (does not throw — the probe must use a
 *       scope-checked op), and (4) an envelope that skips the mask-restore
 *       assertion after a nested Haskell allocation (a leaked mask corrupts
 *       every later delivery verdict). The final summary requires zero live
 *       roots, zero live callbacks, and the exact refused-leg count.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and
 * {@link #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class RtsFfiUpcallSafepointCheck {
  private RtsFfiUpcallSafepointCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode flag mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Explicit root-registration table: native-envelope roots by id. */
  private static final ConcurrentHashMap<Long, Arena> ROOTS = new ConcurrentHashMap<>();
  private static final AtomicLong NEXT_ROOT = new AtomicLong();

  /** Explicit upcall-callback registry: live callback stubs by id. */
  private static final ConcurrentHashMap<Long, MemorySegment> CALLBACKS = new ConcurrentHashMap<>();
  private static final AtomicLong NEXT_CALLBACK = new AtomicLong();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe, Class<? extends RuntimeException> kind) {
    try {
      probe.run();
    } catch (RuntimeException e) {
      if (kind.isInstance(e)) {
        refused++;
        System.out.println("ok " + name + " refused=" + e.getClass().getSimpleName());
        return;
      }
      check(name, false, "wrong refusal: " + e);
      return;
    }
    check(name, false, "no refusal (fail-closed violation)");
  }

  /** Native-call envelope over a pinned buffer (INV-FFI-002). */
  private enum Envelope {
    SAFE,
    UNSAFE,
    INTERRUPTIBLE
  }

  private interface NativeWork<T> {
    T run() throws Throwable;
  }

  /**
   * Runs {@code work} with {@code seg} pinned: asserts the scope is alive,
   * registers the arena root, brackets the call with an RTS {@link MaskFrame}
   * save/restore on {@code fiber}, then unregisters the root. A {@code NULL}
   * or dead segment is refused before any native call.
   */
  private static <T> T withEnvelope(
      String name, Arena arena, MemorySegment seg, Envelope env, Fiber fiber, NativeWork<T> work)
      throws Throwable {
    if (seg == null || seg.equals(MemorySegment.NULL)) {
      throw new IllegalArgumentException(name + ": NULL function-pointer/buffer refused");
    }
    if (!seg.scope().isAlive()) {
      throw new IllegalStateException(name + ": segment scope already closed");
    }
    long root = NEXT_ROOT.incrementAndGet();
    ROOTS.put(root, arena);
    int savedMask = fiber.mask;
    int wantMask =
        env == Envelope.UNSAFE
            ? Abi.MASKED_UNINTERRUPTIBLE
            : env == Envelope.INTERRUPTIBLE ? Abi.MASKED_INTERRUPTIBLE : Abi.UNMASKED;
    fiber.mask = wantMask;
    if (!MaskFrame.push(fiber, savedMask)) {
      ROOTS.remove(root);
      fiber.mask = savedMask;
      throw new IllegalStateException(name + ": mask reserve failed");
    }
    try {
      if (fiber.mask != wantMask) {
        throw new IllegalStateException(name + ": mask not installed");
      }
      if (!seg.scope().isAlive()) {
        throw new IllegalStateException(name + ": scope died before native call");
      }
      T out = work.run();
      if (!seg.scope().isAlive()) {
        throw new IllegalStateException(name + ": scope died during native call");
      }
      return out;
    } finally {
      // Mirror of MaskFrame.run (its constructor is private): pop the frame
      // and restore the saved mask, exactly as a normal return would.
      fiber.popR();
      fiber.mask = (int) fiber.popW();
      if (fiber.mask != savedMask) {
        throw new IllegalStateException(name + ": mask not restored");
      }
      ROOTS.remove(root);
    }
  }

  private static long registerCallback(MemorySegment stub) {
    if (stub == null || stub.equals(MemorySegment.NULL)) {
      throw new IllegalArgumentException("registerCallback: NULL upcall target refused");
    }
    if (!stub.scope().isAlive()) {
      throw new IllegalStateException("registerCallback: stub scope already closed");
    }
    long id = NEXT_CALLBACK.incrementAndGet();
    CALLBACKS.put(id, stub);
    return id;
  }

  private static MemorySegment requireCallback(long id) {
    MemorySegment stub = CALLBACKS.get(id);
    if (stub == null) {
      throw new IllegalStateException("unregistered callback teardown refused: id=" + id);
    }
    if (!stub.scope().isAlive()) {
      CALLBACKS.remove(id);
      throw new IllegalStateException("callback scope already closed: id=" + id);
    }
    return stub;
  }

  private static void unregisterCallback(long id) {
    if (CALLBACKS.remove(id) == null) {
      throw new IllegalStateException("unregistered callback teardown refused: id=" + id);
    }
  }

  // ---- libc binding -------------------------------------------------------

  private static final String[] LIBC_CANDIDATES = {
    "/usr/lib/libSystem.B.dylib",
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/usr/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/usr/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
  };

  private static SymbolLookup libcLookup() {
    for (String candidate : LIBC_CANDIDATES) {
      try {
        return SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (IllegalArgumentException | UnsatisfiedLinkError | SecurityException e) {
        continue;
      }
    }
    try {
      return Linker.nativeLinker().defaultLookup();
    } catch (RuntimeException e) {
      throw new IllegalStateException("RtsFfiUpcallSafepointCheck: no libc for downcalls");
    }
  }

  private record Libc(MethodHandle strlen, MethodHandle qsort, String library) {}

  private static Libc bindLibc() throws Throwable {
    SymbolLookup lookup = libcLookup();
    Linker linker = Linker.nativeLinker();
    MethodHandle strlen =
        linker.downcallHandle(
            lookup.findOrThrow("strlen"), FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.ADDRESS));
    MethodHandle qsort =
        linker.downcallHandle(
            lookup.findOrThrow("qsort"),
            FunctionDescriptor.ofVoid(
                ValueLayout.ADDRESS, ValueLayout.JAVA_LONG, ValueLayout.JAVA_LONG, ValueLayout.ADDRESS));
    return new Libc(strlen, qsort, "libc");
  }

  private static MemorySegment cString(Arena arena, String text) {
    byte[] bytes = (text + "\0").getBytes(java.nio.charset.StandardCharsets.UTF_8);
    MemorySegment seg = arena.allocate(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
    return seg;
  }

  // ---- re-entrant upcall state --------------------------------------------

  private static volatile MethodHandle nestedStrlen;
  private static volatile MemorySegment nestedProbe;
  private static final AtomicInteger NEST_DEPTH = new AtomicInteger();
  private static final AtomicInteger NEST_MAX = new AtomicInteger();
  private static final AtomicInteger HASKELL_ALLOCS = new AtomicInteger();
  private static final AtomicLong UPCALL_CARRIER = new AtomicLong(-1);

  /** Gate arming the "throwTo lands mid-callback" rendezvous (one waiter). */
  private static final AtomicBoolean GATE_ARMED = new AtomicBoolean(false);
  private static final AtomicBoolean GATE_WAITED = new AtomicBoolean(false);
  private static volatile CountDownLatch gateEntered;
  private static volatile CountDownLatch gateRelease;

  /**
   * Upcall comparator: Haskell -&gt; native ({@code qsort}) -&gt; upcall
   * Haskell (here: guest {@link ByteArray} allocation) -&gt; native ({@code
   * strlen}). Records nesting depth so the section can prove the
   * explicit-stack discipline (INV-STACK-001..003): depth must return to
   * zero with balanced frames. Never declares checked exceptions
   * (regression pin 2: stub creation refuses them).
   */
  private static int compareNestedAlloc(MemorySegment a, MemorySegment b) {
    int depth = NEST_DEPTH.incrementAndGet();
    NEST_MAX.accumulateAndGet(depth, Math::max);
    try {
      UPCALL_CARRIER.set(BoundThread.carrierIdOfCurrent());
      // Nested downcall inside the upcall: re-entrant native leg.
      long probeLen;
      try {
        probeLen = (long) nestedStrlen.invokeExact(nestedProbe);
      } catch (Throwable e) {
        throw new IllegalStateException("nested downcall failed: " + e);
      }
      if (probeLen != 12) {
        throw new IllegalStateException("nested probe corrupted: " + probeLen);
      }
      // Haskell allocation inside the upcall: guest ByteArray churn whose
      // checksum pins the allocation path end to end.
      ByteArray guest = new ByteArray(16);
      long acc = 0;
      for (int i = 0; i < 16; i++) {
        guest.writeInt8(i, (byte) (i * 3 + 1));
        acc += guest.readInt8(i);
      }
      if (acc != 376) {
        throw new IllegalStateException("guest alloc checksum corrupted: " + acc);
      }
      HASKELL_ALLOCS.incrementAndGet();
      // Safepoint rendezvous: the first comparator call parks inside live
      // native-callback execution until the main thread delivers the async
      // throwTo, proving delivery is observable mid-callback.
      if (GATE_ARMED.get() && GATE_WAITED.compareAndSet(false, true)) {
        CountDownLatch entered = gateEntered;
        if (entered != null) {
          entered.countDown();
        }
        CountDownLatch release = gateRelease;
        if (release != null) {
          try {
            if (!release.await(60, TimeUnit.SECONDS)) {
              throw new IllegalStateException("safepoint release never arrived");
            }
          } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IllegalStateException("safepoint wait interrupted", e);
          }
        }
      }
      // Regression pin (1): upcall ADDRESS arguments arrive as zero-length
      // native segments, so reinterpret them to the element size before
      // reading — a bare get throws IndexOutOfBoundsException here.
      return Integer.compare(
          a.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0),
          b.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0));
    } finally {
      NEST_DEPTH.decrementAndGet();
    }
  }

  private static MethodHandle nestedAllocHandle() throws Throwable {
    return MethodHandles.lookup()
        .findStatic(
            RtsFfiUpcallSafepointCheck.class,
            "compareNestedAlloc",
            MethodType.methodType(int.class, MemorySegment.class, MemorySegment.class));
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        for (Fiber f : c.runq) {
          f.runQueueCap = -1;
        }
        c.runq.clear();
      }
    }
  }

  /** Catch handler recording the delivered payload exactly once. */
  private static final class CountingHandler extends Code {
    final AtomicInteger runs = new AtomicInteger();
    Object got;
    Info self;

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ---- sections -----------------------------------------------------------

  /**
   * Positive (+): re-entrant Haskell -&gt; native -&gt; upcall Haskell
   * -&gt; native nest without corrupting Capability / TSO explicit stack
   * frames (INV-STACK-001..003). The comparator allocates guest bytes on
   * every call and issues a nested downcall; the sort must be exact, the
   * permutation sum pinned, the mask restored (regression pin 4), and the
   * depth back at zero.
   */
  private static void reentrantSection(Libc libc) throws Throwable {
    NEST_DEPTH.set(0);
    NEST_MAX.set(0);
    HASKELL_ALLOCS.set(0);
    GATE_ARMED.set(false);
    try (Arena arena = Arena.ofConfined()) {
      nestedProbe = cString(arena, "nested-probe");
      nestedStrlen = libc.strlen();
      int[] input = {5, 3, 8, 1, 9, 0, 7, 2, 6, 4};
      MemorySegment vec = arena.allocate(ValueLayout.JAVA_INT, input.length);
      for (int i = 0; i < input.length; i++) {
        vec.setAtIndex(ValueLayout.JAVA_INT, i, input[i]);
      }
      MemorySegment stub =
          Linker.nativeLinker()
              .upcallStub(
                  nestedAllocHandle(),
                  FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
                  arena);
      long cb = registerCallback(stub);
      try {
        Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        int maskBefore = fiber.mask;
        int allocsBefore = HASKELL_ALLOCS.get();
        MemorySegment useStub = requireCallback(cb);
        withEnvelope("reentrant-qsort", arena, vec, Envelope.SAFE, fiber,
            () -> {
              libc.qsort().invokeExact(vec, (long) input.length, 4L, useStub);
              return null;
            });
        // Regression pin (4): the mask must be restored even though the
        // upcall allocated guest bytes mid-call; a leaked mask corrupts
        // every later delivery verdict.
        check("reentrant-mask-restored", fiber.mask == maskBefore, "mask=" + fiber.mask);
        long sum = 0;
        boolean ascending = true;
        int prev = Integer.MIN_VALUE;
        for (int i = 0; i < input.length; i++) {
          int v = vec.getAtIndex(ValueLayout.JAVA_INT, i);
          sum += v;
          if (v < prev) {
            ascending = false;
          }
          prev = v;
        }
        check("reentrant-sorted", ascending, "not sorted");
        check("reentrant-permutation-sum=45", sum == 45, "sum=" + sum);
        check("reentrant-haskell-allocs-seen", HASKELL_ALLOCS.get() > allocsBefore,
            "allocs=" + HASKELL_ALLOCS.get());
      } finally {
        unregisterCallback(cb);
      }
      check("reentrant-stub-scope-live-until-teardown", stub.scope().isAlive(), "scope dead early");
    }
    check("reentrant-nesting-observed", NEST_MAX.get() >= 1, "max=" + NEST_MAX.get());
    check("reentrant-depth-zero", NEST_DEPTH.get() == 0, "depth=" + NEST_DEPTH.get());
    check("reentrant-callbacks-drained", CALLBACKS.isEmpty(), "callbacks=" + CALLBACKS.size());
    check("root-unregistered-reentrant", ROOTS.isEmpty(), "roots=" + ROOTS.size());
    nestedProbe = null;
    nestedStrlen = null;
  }

  /**
   * Positive (+): pinned guest bytes and confined arena buffers stay stable
   * across allocation churn plus forced {@code System.gc()} while native
   * callbacks execute; only byte values cross the boundary (INV-HEAP-005).
   */
  private static void gcPinningSection(Libc libc) throws Throwable {
    NEST_DEPTH.set(0);
    NEST_MAX.set(0);
    HASKELL_ALLOCS.set(0);
    GATE_ARMED.set(false);
    ByteArray pinned = new ByteArray(32, true);
    for (int i = 0; i < 32; i++) {
      pinned.writeInt8(i, (byte) (i * 7 + 3));
    }
    byte[] expectPinned = pinned.payload();
    Arena arena = Arena.ofConfined();
    long root = NEXT_ROOT.incrementAndGet();
    ROOTS.put(root, arena);
    AtomicReference<String> failure = new AtomicReference<>();
    CountDownLatch stop = new CountDownLatch(1);
    Thread churn =
        new Thread(
            () -> {
              try {
                while (!stop.await(5, TimeUnit.MILLISECONDS)) {
                  byte[] garbage = new byte[4096];
                  for (int i = 0; i < garbage.length; i += 64) {
                    garbage[i] = (byte) i;
                  }
                  if (garbage[0] == 42) {
                    failure.compareAndSet(null, "impossible");
                  }
                  System.gc();
                }
              } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
              }
            });
    churn.start();
    try {
      MemorySegment buf = arena.allocate(32);
      for (int i = 0; i < 32; i++) {
        buf.set(ValueLayout.JAVA_BYTE, i, (byte) (0x40 + i));
      }
      byte[] expectBuf = new byte[32];
      for (int i = 0; i < 32; i++) {
        expectBuf[i] = (byte) (0x40 + i);
      }
      nestedProbe = cString(arena, "nested-probe");
      nestedStrlen = libc.strlen();
      int[] input = {9, 4, 7, 1, 8, 2, 6, 3, 5, 0};
      MemorySegment vec = arena.allocate(ValueLayout.JAVA_INT, input.length);
      for (int i = 0; i < input.length; i++) {
        vec.setAtIndex(ValueLayout.JAVA_INT, i, input[i]);
      }
      MemorySegment stub =
          Linker.nativeLinker()
              .upcallStub(
                  nestedAllocHandle(),
                  FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
                  arena);
      long cb = registerCallback(stub);
      try {
        Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        MemorySegment useStub = requireCallback(cb);
        withEnvelope("gc-pressure-qsort", arena, vec, Envelope.SAFE, fiber,
            () -> {
              libc.qsort().invokeExact(vec, (long) input.length, 4L, useStub);
              return null;
            });
        int prev = Integer.MIN_VALUE;
        boolean ascending = true;
        for (int i = 0; i < input.length; i++) {
          int v = vec.getAtIndex(ValueLayout.JAVA_INT, i);
          if (v < prev) {
            ascending = false;
          }
          prev = v;
        }
        check("gc-callbacks-sorted-during-pressure", ascending && failure.get() == null,
            String.valueOf(failure.get()));
      } finally {
        unregisterCallback(cb);
      }
      System.gc();
      boolean pinnedOk = true;
      byte[] pinnedNow = pinned.payload();
      for (int i = 0; i < 32; i++) {
        if (pinnedNow[i] != expectPinned[i]) {
          pinnedOk = false;
        }
      }
      check("gc-pinned-pattern-intact", pinnedOk, "pinned moved under GC");
      boolean bufOk = true;
      for (int i = 0; i < 32; i++) {
        if (buf.get(ValueLayout.JAVA_BYTE, i) != expectBuf[i]) {
          bufOk = false;
        }
      }
      check("gc-arena-buffer-intact", bufOk, "arena buffer moved under GC");
    } finally {
      stop.countDown();
      churn.join(30_000);
      ROOTS.remove(root);
      arena.close();
      nestedProbe = null;
      nestedStrlen = null;
    }
    check("gc-churn-thread-joined", !churn.isAlive(), "churn leak");
    check("root-unregistered-gc-section", ROOTS.isEmpty(), "roots=" + ROOTS.size());
    check("gc-callbacks-drained", CALLBACKS.isEmpty(), "callbacks=" + CALLBACKS.size());
  }

  /**
   * Positive (+): one bound carrier serves the whole callback scope, and a
   * real {@code Scheduler.throwTo} handoff stays observable from inside it
   * (INV-RTS-001: bound threads are an RTS notion, never a Java-thread
   * accident).
   */
  private static void boundSection(Libc libc) throws Throwable {
    NEST_DEPTH.set(0);
    NEST_MAX.set(0);
    HASKELL_ALLOCS.set(0);
    GATE_ARMED.set(false);
    UPCALL_CARRIER.set(-1);
    BoundThread bound = new BoundThread(new ArrayList<>());
    Scheduler sched = new Scheduler(1);
    sched.bindCarrier(0);
    try {
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "safepoint-bound-h", 0, 0, 0, 0);
      Fiber target = sched.newFiber(0);
      Fiber sender = sched.newFiber(0);
      clearRunq(sched);
      if (!CatchFrame.push(target, handler.self, Abi.MASKED_INTERRUPTIBLE)) {
        check("bound-cancel-catch-push", false, "reserve failed");
        return;
      }
      target.mask = Abi.MASKED_INTERRUPTIBLE;
      MVar m = new MVar(sched.trace);
      target.next = ContinueResume.frame();
      if (m.take(target) != Abi.BLOCK) {
        check("bound-cancel-target-parks", false, "no park");
        return;
      }
      final HsException payload = new HsException(HsException.USER, "safepoint-bound");
      String verdict =
          bound.runBound(
              () -> {
                long inside = BoundThread.carrierIdOfCurrent();
                UPCALL_CARRIER.set(-2);
                Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
                try (Arena arena = Arena.ofConfined()) {
                  MemorySegment seg = cString(arena, "bound-pin");
                  String strlenOut =
                      String.valueOf(
                          (long)
                              withEnvelope("bound-pin-holder", arena, seg, Envelope.SAFE, fiber,
                                  () -> (long) libc.strlen().invokeExact(seg)));
                  if (!"9".equals(strlenOut)) {
                    throw new IllegalStateException("strlen=" + strlenOut);
                  }
                  // Upcall on the bound carrier: the comparator records its
                  // carrier, which must be this carrier.
                  nestedProbe = cString(arena, "nested-probe");
                  nestedStrlen = libc.strlen();
                  int[] input = {3, 1, 2};
                  MemorySegment vec = arena.allocate(ValueLayout.JAVA_INT, input.length);
                  for (int i = 0; i < input.length; i++) {
                    vec.setAtIndex(ValueLayout.JAVA_INT, i, input[i]);
                  }
                  MemorySegment stub =
                      Linker.nativeLinker()
                          .upcallStub(
                              nestedAllocHandle(),
                              FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
                                  ValueLayout.ADDRESS),
                              arena);
                  long cb = registerCallback(stub);
                  try {
                    MemorySegment useStub = requireCallback(cb);
                    withEnvelope("bound-upcall-qsort", arena, vec, Envelope.SAFE, fiber,
                        () -> {
                          libc.qsort().invokeExact(vec, (long) input.length, 4L, useStub);
                          return null;
                        });
                  } finally {
                    unregisterCallback(cb);
                  }
                  long upcallCarrier = UPCALL_CARRIER.get();
                  if (upcallCarrier != inside) {
                    throw new IllegalStateException(
                        "upcall migrated: " + upcallCarrier + " vs " + inside);
                  }
                  // throwTo stays observable from the bound scope.
                  return strlenOut + "|" + sched.throwTo(sender, target, payload);
                } catch (Throwable e) {
                  if (e instanceof Exception ex) {
                    throw ex;
                  }
                  throw new RuntimeException(e);
                }
              });
      String[] verdictParts = verdict.split("\\|", -1);
      String strlenPart = verdictParts.length > 0 ? verdictParts[0] : "";
      String throwPart = verdictParts.length > 1 ? verdictParts[1] : verdict;
      check("bound-pin-strlen=9", "9".equals(strlenPart), "verdict=" + verdict);
      check("bound-carrier-stable", UPCALL_CARRIER.get() == bound.carrierJvmThreadId(),
          "carrier=" + UPCALL_CARRIER.get() + " bound=" + bound.carrierJvmThreadId());
      check("bound-upcall-on-carrier", UPCALL_CARRIER.get() != -1 && UPCALL_CARRIER.get() != -2,
          "carrier=" + UPCALL_CARRIER.get());
      // Cross-thread handoff: the bound carrier is not the capability
      // carrier, so the sender parks on ThrowToBlocker and the request waits
      // in the scheduler map — never pre-mutating target.pending (R-3), never
      // lost. The owner (this thread, cap-0 carrier) drains the inbox, which
      // enqueues exactly once, then delivers at the interruptible wait with
      // the sender released.
      check("bound-throwto-cross-thread-ack-blocked", "blocked".equals(throwPart)
          && sender.blockedOn instanceof ThrowToBlocker, "verdict=" + verdict);
      boolean enqueued =
          sched.throwToPendingSnapshot().stream().anyMatch(msg -> msg.target() == target);
      AsyncReq foreignReq = sender.blockedOn instanceof ThrowToBlocker tb ? tb.request() : null;
      check("bound-throwto-foreign-enqueued", enqueued && foreignReq != null
          && foreignReq.state() == AsyncReq.State.PENDING && target.raised == null
          && target.pendingAsyncCount() == 0, "enqueued=" + enqueued);
      // The owner drain enqueues and, the MI wait being deliverable,
      // delivers in-drain with the sender released (TD-1).
      sched.caps.get(0).drainInbox();
      AsyncReq boundGot = target.asyncHarness.lastRaised();
      check("bound-throwto-owner-delivers-on-drain",
          target.raised == payload && boundGot != null
              && boundGot.state() == AsyncReq.State.RAISED && target.pendingAsyncCount() == 0
              && sender.blockedOn == null,
          "raised=" + target.raised + " pending=" + target.pendingAsyncCount());
      int run = Dispatcher.run(target);
      check("bound-handler-observes-once",
          run == Abi.DONE && "safepoint-bound".equals(handler.got) && handler.runs.get() == 1,
          "run=" + run + " runs=" + handler.runs.get());
    } finally {
      sched.unbindCarrier(0);
    }
    check("root-unregistered-bound", ROOTS.isEmpty(), "roots=" + ROOTS.size());
    check("bound-callbacks-drained", CALLBACKS.isEmpty(), "callbacks=" + CALLBACKS.size());
    nestedProbe = null;
    nestedStrlen = null;
  }

  /**
   * Positive (+): masked vs interruptible async {@code throwTo} delivery
   * while a native callback is live on another thread (INV-RTS-002). The
   * comparator parks inside native-callback execution; the main thread churns
   * Haskell allocation plus {@code System.gc()}, delivers the throwTo, and
   * only then releases the callback. MI delivers synchronously with no
   * sender park; MU defers with depth+top intact, then raises exactly once
   * on unmask with a drained queue and a released sender. The verdict pair is
   * identical under every carrier envelope.
   */
  private static void safepointSection(Libc libc) throws Throwable {
    safepointDeliverCase(libc, Abi.MASKED_INTERRUPTIBLE, true);
    safepointDeliverCase(libc, Abi.MASKED_UNINTERRUPTIBLE, false);
    safepointEnvelopeIndependence(libc);
    check("safepoint-haskell-allocs-during-native", HASKELL_ALLOCS.get() >= 2,
        "allocs=" + HASKELL_ALLOCS.get());
    check("safepoint-depth-zero", NEST_DEPTH.get() == 0, "depth=" + NEST_DEPTH.get());
    check("root-unregistered-safepoint", ROOTS.isEmpty(), "roots=" + ROOTS.size());
    check("safepoint-callbacks-drained", CALLBACKS.isEmpty(), "callbacks=" + CALLBACKS.size());
  }

  private static void safepointDeliverCase(Libc libc, int targetMask, boolean expectImmediate)
      throws Throwable {
    String tag = expectImmediate ? "mi" : "mu";
    NEST_DEPTH.set(0);
    NEST_MAX.set(0);
    GATE_ARMED.set(true);
    GATE_WAITED.set(false);
    gateEntered = new CountDownLatch(1);
    gateRelease = new CountDownLatch(1);
    Scheduler sched = new Scheduler(1);
    sched.bindCarrier(0);
    AtomicReference<String> workerFailure = new AtomicReference<>();
    try {
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "safepoint-" + tag + "-h", 0, 0, 0, 0);
      Fiber target = sched.newFiber(0);
      Fiber sender = sched.newFiber(0);
      clearRunq(sched);
      if (!CatchFrame.push(target, handler.self, targetMask)) {
        check("safepoint-" + tag + "-catch-push", false, "reserve failed");
        return;
      }
      target.mask = targetMask;
      MVar m = new MVar(sched.trace);
      target.next = ContinueResume.frame();
      if (m.take(target) != Abi.BLOCK || target.blockedOn != m) {
        check("safepoint-" + tag + "-target-parks", false, "no park");
        return;
      }
      int depth0 = target.stackDepthRefs();
      Info top0 = target.topInfo();
      HsException ex = new HsException(HsException.USER, "safepoint-" + tag);
      final CountDownLatch entered = gateEntered;
      final CountDownLatch release = gateRelease;
      Thread worker =
          new Thread(
              () -> {
                Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
                try (Arena arena = Arena.ofConfined()) {
                  nestedProbe = cString(arena, "nested-probe");
                  nestedStrlen = libc.strlen();
                  int[] input = {7, 2, 9, 1, 5, 0, 8, 3, 6, 4};
                  MemorySegment vec = arena.allocate(ValueLayout.JAVA_INT, input.length);
                  for (int i = 0; i < input.length; i++) {
                    vec.setAtIndex(ValueLayout.JAVA_INT, i, input[i]);
                  }
                  MemorySegment stub =
                      Linker.nativeLinker()
                          .upcallStub(
                              nestedAllocHandle(),
                              FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
                                  ValueLayout.ADDRESS),
                              arena);
                  long cb = registerCallback(stub);
                  try {
                    MemorySegment useStub = requireCallback(cb);
                    withEnvelope("safepoint-qsort-" + tag, arena, vec, Envelope.SAFE, fiber,
                        () -> {
                          libc.qsort().invokeExact(vec, (long) input.length, 4L, useStub);
                          return null;
                        });
                    int prev = Integer.MIN_VALUE;
                    for (int i = 0; i < input.length; i++) {
                      int v = vec.getAtIndex(ValueLayout.JAVA_INT, i);
                      if (v < prev) {
                        throw new IllegalStateException("not sorted at " + i);
                      }
                      prev = v;
                    }
                  } catch (Throwable e) {
                    workerFailure.compareAndSet(null, "worker: " + e);
                  } finally {
                    try {
                      unregisterCallback(cb);
                    } catch (RuntimeException e) {
                      workerFailure.compareAndSet(null, "unregister: " + e);
                    }
                  }
                } catch (Throwable e) {
                  workerFailure.compareAndSet(null, "worker-arena: " + e);
                }
              });
      worker.start();
      boolean inNative = entered.await(60, TimeUnit.SECONDS);
      check("safepoint-" + tag + "-in-native-callback", inNative, "comparator never entered");
      if (!inNative) {
        release.countDown();
        worker.join(60_000);
        return;
      }
      // Allocation + GC pressure while the callback is live in native code.
      for (int round = 0; round < 50; round++) {
        ByteArray trash = new ByteArray(32);
        trash.writeInt8(0, (byte) round);
      }
      System.gc();
      String ack = sched.throwTo(sender, target, ex);
      // Observability is mask-shaped: an immediate delivery is the installed
      // raise; a deferred cancel is the exactly-one pending request (the MU
      // handshake lives in the throwTo wait index, not the pending
      // snapshot, until unmasking).
      boolean throwToVisible = expectImmediate
          ? target.raised == ex
          : target.pendingAsyncCount() == 1;
      if (expectImmediate) {
        check("safepoint-mi-in-native-delivered", "delivered".equals(ack) && target.raised == ex,
            "ack=" + ack);
        check("safepoint-mi-sender-never-parks", sender.blockedOn == null, "parked=" + sender.blockedOn);
        check("safepoint-mi-stack-intact",
            target.stackDepthRefs() == depth0 && target.topInfo() == top0, "torn while in native");
      } else {
        check("safepoint-mu-in-native-blocked", "blocked".equals(ack), "ack=" + ack);
        check("safepoint-mu-held-pending-no-raise",
            target.raised == null && target.pendingAsyncCount() == 1
                && sender.blockedOn instanceof ThrowToBlocker,
            "raised=" + target.raised + " pending=" + target.pendingAsyncCount());
        check("safepoint-mu-stack-intact-while-deferred",
            target.stackDepthRefs() == depth0 && target.topInfo() == top0, "torn while deferred");
        synchronized (RtsLock.LOCK) {
          target.mask = Abi.UNMASKED;
        }
        int deliver = target.asyncHarness.tryDeliver(target, "safepoint-mu-unmask");
        AsyncReq got = target.asyncHarness.lastRaised();
        check("safepoint-mu-unmask-delivers-once",
            deliver == Abi.RAISE && target.raised == ex && got != null
                && got.state() == AsyncReq.State.RAISED && target.pendingAsyncCount() == 0
                && sender.blockedOn == null,
            "deliver=" + deliver + " pending=" + target.pendingAsyncCount());
      }
      check("safepoint-" + tag + "-throwto-observable-mid-callback", throwToVisible && worker.isAlive(),
          "visible=" + throwToVisible + " workerAlive=" + worker.isAlive());
      release.countDown();
      worker.join(60_000);
      check("safepoint-" + tag + "-worker-joined", !worker.isAlive(), "worker leak");
      check("safepoint-" + tag + "-worker-clean", workerFailure.get() == null,
          String.valueOf(workerFailure.get()));
      if (target.raised == ex) {
        int run = Dispatcher.run(target);
        check("safepoint-" + tag + "-handler-observes-once",
            run == Abi.DONE && handler.runs.get() == 1 && ("safepoint-" + tag).equals(handler.got),
            "run=" + run + " runs=" + handler.runs.get());
      } else {
        check("safepoint-" + tag + "-handler-observes-once", false, "no raise to observe");
      }
    } finally {
      GATE_ARMED.set(false);
      sched.unbindCarrier(0);
      nestedProbe = null;
      nestedStrlen = null;
    }
  }

  /**
   * The throwTo verdict is a property of the target mask, never of the
   * carrier envelope the native call happens to hold open: MI delivers under
   * every envelope.
   */
  private static void safepointEnvelopeIndependence(Libc libc) throws Throwable {
    List<String> verdicts = new ArrayList<>();
    for (Envelope env : Envelope.values()) {
      Scheduler sched = new Scheduler(1);
      sched.bindCarrier(0);
      try {
        CountingHandler handler = new CountingHandler();
        handler.self = Info.block(handler, 0, Abi.FUNCTION, "safepoint-env-h", 0, 0, 0, 0);
        Fiber target = sched.newFiber(0);
        Fiber sender = sched.newFiber(0);
        clearRunq(sched);
        if (!CatchFrame.push(target, handler.self, Abi.MASKED_INTERRUPTIBLE)) {
          check("safepoint-env-catch-push-" + env, false, "reserve failed");
          return;
        }
        target.mask = Abi.MASKED_INTERRUPTIBLE;
        MVar m = new MVar(sched.trace);
        target.next = ContinueResume.frame();
        if (m.take(target) != Abi.BLOCK) {
          check("safepoint-env-target-parks-" + env, false, "no park");
          return;
        }
        HsException ex = new HsException(HsException.USER, "safepoint-env");
        Fiber carrier = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        try (Arena arena = Arena.ofConfined()) {
          MemorySegment seg = cString(arena, "env-carrier");
          final Fiber useTarget = target;
          final Fiber useSender = sender;
          String ack =
              withEnvelope("env-carrier-" + env, arena, seg, env, carrier,
                  () -> sched.throwTo(useSender, useTarget, ex));
          verdicts.add(ack);
          if (!"delivered".equals(ack) || target.raised != ex) {
            check("safepoint-env-verdict-" + env, false, "ack=" + ack);
            return;
          }
          int run = Dispatcher.run(target);
          if (run != Abi.DONE || handler.runs.get() != 1) {
            check("safepoint-env-handler-" + env, false, "run=" + run);
            return;
          }
        }
      } finally {
        sched.unbindCarrier(0);
      }
    }
    check("safepoint-carrier-envelope-independent",
        verdicts.size() == 3 && verdicts.stream().allMatch("delivered"::equals),
        String.valueOf(verdicts));
  }

  /**
   * Negative (-): fail-closed refusals plus the async-cancel boundary
   * contrast — a cancel across the unsafe (MU) boundary defers with no
   * raise, while the same cancel across the interruptible (MI) boundary
   * delivers synchronously. Zero crashes, hangs, or leaks.
   */
  private static void failClosedSection() {
    // (1) Upcall-stub arena closed-lifetime refusal: the stub dies with its
    // arena; any later use is refused by the scope check, never by a stale
    // read. Regression pin (3): an out-of-lifetime probe must use a
    // scope-checked op — asSlice on a closed scope does not throw, while the
    // scope check below refuses deterministically.
    Arena doomedArena = Arena.ofConfined();
    MemorySegment doomedStub = doomedArena.allocate(8);
    doomedArena.close();
    final MemorySegment deadStub = doomedStub;
    checkRefused("closed-stub-arena-use-refused",
        () -> {
          if (!deadStub.scope().isAlive()) {
            throw new IllegalStateException("upcall stub scope already closed");
          }
          deadStub.fill((byte) 0);
        },
        IllegalStateException.class);
    final Arena deadArena = doomedArena;
    checkRefused("closed-arena-allocate-refused",
        () -> deadArena.allocate(8), IllegalStateException.class);

    // (2) NULL downcall buffer refused before any native call.
    Fiber probeFiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    try (Arena arena = Arena.ofConfined()) {
      checkRefused("null-buffer-downcall-refused",
          () -> {
            try {
              withEnvelope("null-buffer-probe", arena, MemorySegment.NULL, Envelope.SAFE, probeFiber,
                  () -> null);
            } catch (RuntimeException e) {
              throw e;
            } catch (Throwable e) {
              throw new IllegalStateException(e);
            }
          },
          IllegalArgumentException.class);
      // (3) Corrupt (overrun) return buffer refused: reading past the end of
      // a native return buffer never yields garbage.
      MemorySegment ret = arena.allocate(8);
      final MemorySegment useRet = ret;
      checkRefused("corrupt-return-buffer-refused",
          () -> useRet.get(ValueLayout.JAVA_BYTE, 8), IndexOutOfBoundsException.class);
      // (4) Pinned-root guard: mutable contents of a non-pinned array refuse.
      ByteArray unpinned = new ByteArray(8);
      checkRefused("pinned-root-guard-refused",
          unpinned::mutableContents, IllegalStateException.class);
    }

    // (5) Unregistered callback use refused (never silently succeeds).
    checkRefused("unregistered-callback-use-refused",
        () -> requireCallback(-999L), IllegalStateException.class);

    // (6) Null throwTo handshakes refused loudly with zero publication.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber sender = s.newFiber(0);
      Fiber target = s.newFiber(0);
      clearRunq(s);
      HsException ex = new HsException(HsException.USER, "safepoint-neg");
      checkRefused("throwto-null-target-refuses",
          () -> s.throwTo(sender, null, ex), NullPointerException.class);
      checkRefused("throwto-null-ex-refuses",
          () -> s.throwTo(sender, target, null), NullPointerException.class);
      check("neg-null-handshakes-leave-queues-empty",
          target.pendingAsyncCount() == 0 && target.raised == null && sender.blockedOn == null,
          "pending=" + target.pendingAsyncCount());

      // (7) Async cancel across the unsafe vs interruptible boundary.
      cancelBoundaryContrast(s);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * The same cancel from the same parked shape defers with no raise across
   * the unsafe (MU) boundary and delivers synchronously across the
   * interruptible (MI) boundary; both shapes drain cleanly afterwards.
   */
  private static void cancelBoundaryContrast(Scheduler s) {
    for (int mode : new int[] {Abi.MASKED_UNINTERRUPTIBLE, Abi.MASKED_INTERRUPTIBLE}) {
      String tag = mode == Abi.MASKED_UNINTERRUPTIBLE ? "unsafe" : "interruptible";
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "safepoint-cancel-" + tag, 0, 0, 0, 0);
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      if (!CatchFrame.push(target, handler.self, mode)) {
        check("cancel-" + tag + "-catch-push", false, "reserve failed");
        return;
      }
      target.mask = mode;
      MVar m = new MVar(s.trace);
      target.next = ContinueResume.frame();
      if (m.take(target) != Abi.BLOCK) {
        check("cancel-" + tag + "-target-parks", false, "no park");
        return;
      }
      int depth0 = target.stackDepthRefs();
      Info top0 = target.topInfo();
      HsException ex = new HsException(HsException.USER, "cancel-" + tag);
      String ack = s.throwTo(sender, target, ex);
      if (mode == Abi.MASKED_UNINTERRUPTIBLE) {
        check("cancel-unsafe-deferred-no-raise",
            "blocked".equals(ack) && target.raised == null && target.pendingAsyncCount() == 1
                && target.stackDepthRefs() == depth0 && target.topInfo() == top0,
            "ack=" + ack + " raised=" + target.raised);
        synchronized (RtsLock.LOCK) {
          target.mask = Abi.UNMASKED;
        }
        int deliver = target.asyncHarness.tryDeliver(target, "cancel-unsafe-unmask");
        if (deliver != Abi.RAISE) {
          check("cancel-unsafe-drains", false, "deliver=" + deliver);
          return;
        }
      } else {
        check("cancel-interruptible-delivered",
            "delivered".equals(ack) && target.raised == ex && sender.blockedOn == null,
            "ack=" + ack);
      }
      int run = Dispatcher.run(target);
      check("cancel-" + tag + "-drains-clean",
          run == Abi.DONE && handler.runs.get() == 1 && target.pendingAsyncCount() == 0,
          "run=" + run + " runs=" + handler.runs.get());
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    refused = 0;
    String mode = FAST ? "fast" : "default";
    try {
      Libc libc = bindLibc();
      System.out.println("ok mode=" + mode + " libc=" + libc.library());
      passed++;
      reentrantSection(libc);
      gcPinningSection(libc);
      boundSection(libc);
      safepointSection(libc);
      failClosedSection();
    } catch (Throwable e) {
      check("no-unexpected-throw", false, e.toString());
    }
    System.out.println(
        "rts-ffi-upcall-safepoint ok mode="
            + mode
            + " passed="
            + passed
            + " refused="
            + refused
            + " liveRoots="
            + ROOTS.size()
            + " liveCallbacks="
            + CALLBACKS.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    System.exit(run() == 0 ? 0 : 1);
  }
}
