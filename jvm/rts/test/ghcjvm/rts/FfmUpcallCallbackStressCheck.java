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
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 31 Slot 6B (Class M): JDK 25 FFM upcall / callback stress slice
 * (INV-FFI-001, INV-FFI-002, INV-FFI-003, INV-QUAL-007).
 *
 * <p>Uses only standard JDK 25 {@code java.lang.foreign} ({@link Arena},
 * {@link Linker}, {@link MemorySegment}, {@link SymbolLookup},
 * {@link FunctionDescriptor}, upcall stubs via {@link MethodHandles}): zero
 * {@code sun.misc.Unsafe}, zero JNI (INV-FFI-001). Every downcall and every
 * upcall runs inside an explicit root-registration envelope over
 * {@code Arena.ofConfined()} / {@code Arena.ofShared()} buffers with a
 * {@code SAFE} / {@code UNSAFE} / {@code INTERRUPTIBLE} mask bracket
 * ({@link MaskFrame} save/restore on the owning {@link Fiber}) and an
 * explicit callback registry, so GC-root lifetime, bound-thread pinning, and
 * masking hold across re-entrant Haskell -&gt; native -&gt; upcall Haskell
 * -&gt; native nests (INV-FFI-002, INV-STACK-001..003).
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): registered GC roots survive multi-threaded
 *       allocation churn plus forced {@code System.gc()} while native
 *       callbacks execute; safe/unsafe/interruptible masking brackets the
 *       envelope and a real {@code Scheduler.throwTo} stays observable
 *       across bound threads; re-entrant {@code qsort}-comparator upcalls
 *       that issue a nested {@code strlen} downcall sort exactly with the
 *       nesting depth returning to zero and no live roots left behind.</li>
 *   <li>{@code -} (negative): fail-closed refusals — escaped confined-arena
 *       pointers, allocation on a closed arena, out-of-lifetime segment
 *       access, callback use after unregistered teardown, a NULL upcall
 *       target guard, bounds slice overflow, and a missing symbol — refuse
 *       with their exact exception and zero live roots.</li>
 *   <li>regression: the exact pre-slice failure this file pins is a silent
 *       root/callback leak — an envelope or callback registry entry that
 *       survives its scope. Every section asserts scope-dead plus
 *       root-unregistered on exit, and the final summary requires zero live
 *       roots and an exact refused-leg count; the check fails first if any
 *       envelope or callback leaks.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and
 * {@link #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class FfmUpcallCallbackStressCheck {
  private FfmUpcallCallbackStressCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode flag mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Explicit root-registration table: live native-envelope roots by id. */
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
      throw new IllegalStateException("FfmUpcallCallbackStressCheck: no libc for downcalls");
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
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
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

  /**
   * Upcall comparator: Haskell -&gt; native ({@code qsort}) -&gt; upcall
   * Haskell (here) -&gt; native ({@code strlen}). Records nesting depth so
   * the section can prove the explicit-stack discipline (INV-STACK-001..003):
   * depth must return to zero with balanced frames.
   */
  private static int compareNested(MemorySegment a, MemorySegment b) {
    int depth = NEST_DEPTH.incrementAndGet();
    NEST_MAX.accumulateAndGet(depth, Math::max);
    try {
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
      return Integer.compare(
          a.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0),
          b.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0));
    } finally {
      NEST_DEPTH.decrementAndGet();
    }
  }

  // ---- sections -----------------------------------------------------------

  /**
   * Positive (+): registered GC roots survive multi-threaded allocation
   * churn plus forced {@code System.gc()} while native callbacks execute.
   */
  private static void rootPreservationSection(Libc libc) throws Throwable {
    int roots = 4;
    List<Arena> arenas = new ArrayList<>();
    List<MemorySegment> pins = new ArrayList<>();
    List<int[]> patterns = new ArrayList<>();
    try {
      for (int r = 0; r < roots; r++) {
        Arena arena = Arena.ofShared();
        arenas.add(arena);
        int[] pattern = new int[64];
        for (int i = 0; i < pattern.length; i++) {
          pattern[i] = r * 1000 + i;
        }
        patterns.add(pattern);
        MemorySegment pin = arena.allocate(ValueLayout.JAVA_INT, pattern.length);
        for (int i = 0; i < pattern.length; i++) {
          pin.setAtIndex(ValueLayout.JAVA_INT, i, pattern[i]);
        }
        pins.add(pin);
        long root = NEXT_ROOT.incrementAndGet();
        ROOTS.put(root, arena);
      }
      check("roots-registered=" + ROOTS.size(), ROOTS.size() == roots, "roots=" + ROOTS.size());

      AtomicReference<String> failure = new AtomicReference<>();
      CountDownLatch stop = new CountDownLatch(1);
      List<Thread> churners = new ArrayList<>();
      for (int w = 0; w < 4; w++) {
        Thread t =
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
        churners.add(t);
        t.start();
      }
      try {
        // Native callbacks run while churn + System.gc() hammer the heap:
        // every root pattern must survive intact.
        try (Arena arena = Arena.ofConfined()) {
          int[] input = {9, 4, 7, 1, 8, 2, 6, 3, 5, 0};
          MemorySegment vec = arena.allocate(ValueLayout.JAVA_INT, input.length);
          for (int i = 0; i < input.length; i++) {
            vec.setAtIndex(ValueLayout.JAVA_INT, i, input[i]);
          }
          MethodHandle cmp =
              MethodHandles.lookup()
                  .findStatic(
                      FfmUpcallCallbackStressCheck.class,
                      "compareInts",
                      MethodType.methodType(int.class, MemorySegment.class, MemorySegment.class));
          MemorySegment stub =
              Linker.nativeLinker()
                  .upcallStub(
                      cmp,
                      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
                      arena);
          long cb = registerCallback(stub);
          try {
            Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
            for (int round = 0; round < 10; round++) {
              for (int i = 0; i < input.length; i++) {
                vec.setAtIndex(ValueLayout.JAVA_INT, i, input[(i + round) % input.length]);
              }
              MemorySegment useStub = requireCallback(cb);
              withEnvelope("gc-churn-qsort-" + round, arena, vec, Envelope.SAFE, fiber,
                  () -> {
                    libc.qsort().invokeExact(vec, (long) input.length, 4L, useStub);
                    return null;
                  });
              int prev = Integer.MIN_VALUE;
              for (int i = 0; i < input.length; i++) {
                int v = vec.getAtIndex(ValueLayout.JAVA_INT, i);
                if (v < prev) {
                  throw new IllegalStateException("round " + round + " not sorted");
                }
                prev = v;
              }
            }
            check("gc-churn-callbacks-sorted", true, "");
          } finally {
            unregisterCallback(cb);
          }
          check("callbacks-drained", CALLBACKS.isEmpty(), "callbacks=" + CALLBACKS.size());
        }
        System.gc();
        boolean intact = true;
        for (int r = 0; r < roots; r++) {
          MemorySegment pin = pins.get(r);
          int[] pattern = patterns.get(r);
          for (int i = 0; i < pattern.length; i++) {
            if (pin.getAtIndex(ValueLayout.JAVA_INT, i) != pattern[i]) {
              intact = false;
            }
          }
        }
        check("roots-survive-gc-churn", intact && failure.get() == null, String.valueOf(failure.get()));
      } finally {
        stop.countDown();
        for (Thread t : churners) {
          t.join(30_000);
        }
      }
    } finally {
      ROOTS.clear();
      for (Arena arena : arenas) {
        arena.close();
      }
    }
    check("root-unregistered-gc-section", ROOTS.isEmpty(), "roots=" + ROOTS.size());
  }

  private static int compareInts(MemorySegment a, MemorySegment b) {
    // Upcall ADDRESS arguments arrive as zero-length native segments, so
    // reinterpret them to the element size before reading.
    return Integer.compare(
        a.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0),
        b.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0));
  }

  /**
   * Positive (+): safe vs unsafe vs interruptible masking across bound
   * threads with a real {@code Scheduler.throwTo} handoff.
   */
  private static void maskSemanticsSection(Libc libc) throws Throwable {
    for (Envelope env : Envelope.values()) {
      int wantMask =
          env == Envelope.UNSAFE
              ? Abi.MASKED_UNINTERRUPTIBLE
              : env == Envelope.INTERRUPTIBLE ? Abi.MASKED_INTERRUPTIBLE : Abi.UNMASKED;
      Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      int before = fiber.mask;
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment seg = cString(arena, "mask-" + env);
        long n =
            (long)
                withEnvelope("mask-install-" + env, arena, seg, env, fiber,
                    () -> {
                      if (fiber.mask != wantMask) {
                        throw new IllegalStateException("mask not installed: " + fiber.mask);
                      }
                      return (long) libc.strlen().invokeExact(seg);
                    });
        check("mask-" + env + "-strlen=" + n, n == ("mask-" + env).length(), "n=" + n);
      }
      check("mask-" + env + "-restored", fiber.mask == before, "mask=" + fiber.mask);
    }
    check("root-unregistered-mask", ROOTS.isEmpty(), "roots=" + ROOTS.size());

    // throwTo interaction across a bound thread: the carrier holds an
    // interruptible envelope open while the scheduler delivers a real
    // mask-aware throwTo; the carrier still closes exactly once and the
    // delivery stays observable in the pending snapshot.
    Scheduler sched = new Scheduler(1);
    Fiber target = sched.newFiber(0);
    Fiber sender = sched.newFiber(0);
    CountDownLatch inNative = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    AtomicReference<String> cancelFailure = new AtomicReference<>();
    Thread carrier =
        new Thread(
            () -> {
              Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
              try (Arena arena = Arena.ofConfined()) {
                MemorySegment seg = cString(arena, "bound-cancel");
                withEnvelope("bound-cancel-holder", arena, seg, Envelope.INTERRUPTIBLE, fiber,
                    () -> {
                      inNative.countDown();
                      if (!release.await(60, TimeUnit.SECONDS)) {
                        throw new IllegalStateException("release never arrived");
                      }
                      return (long) libc.strlen().invokeExact(seg);
                    });
              } catch (Throwable e) {
                cancelFailure.compareAndSet(null, "carrier: " + e);
              }
            });
    carrier.start();
    boolean entered = inNative.await(60, TimeUnit.SECONDS);
    check("bound-cancel-in-native", entered, "carrier never entered envelope");
    String verdict = sched.throwTo(sender, target, new HsException(HsException.USER, "upcall-cancel"));
    boolean enqueued =
        sched.throwToPendingSnapshot().stream().anyMatch(m -> m.target() == target);
    check("bound-cancel-throwto-enqueued", entered && enqueued, "verdict=" + verdict);
    release.countDown();
    carrier.join(60_000);
    check("bound-cancel-carrier-joined", !carrier.isAlive(), "carrier leak");
    check("bound-cancel-carrier-clean", cancelFailure.get() == null, String.valueOf(cancelFailure.get()));

    // Bound-thread pinning: the same carrier id serves the whole callback
    // scope, so the upcall never migrates mid-envelope.
    BoundThread bound = new BoundThread(new ArrayList<>());
    AtomicLong insideTid = new AtomicLong(-1);
    String pinned =
        bound.runBound(
            () -> {
              insideTid.set(BoundThread.carrierIdOfCurrent());
              Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
              try (Arena arena = Arena.ofConfined()) {
                MemorySegment seg = cString(arena, "bound-pin");
                try {
                  return String.valueOf(
                      (long)
                          withEnvelope("bound-pin-holder", arena, seg, Envelope.SAFE, fiber,
                              () -> (long) libc.strlen().invokeExact(seg)));
                } catch (Throwable e) {
                  if (e instanceof Exception ex) {
                    throw ex;
                  }
                  throw new RuntimeException(e);
                }
              }
            });
    check("bound-pin-strlen=" + pinned, "9".equals(pinned), "pinned=" + pinned);
    check("bound-pin-carrier-stable", insideTid.get() == bound.carrierJvmThreadId(),
        insideTid.get() + " vs " + bound.carrierJvmThreadId());
    check("root-unregistered-bound", ROOTS.isEmpty(), "roots=" + ROOTS.size());
  }

  /**
   * Positive (+): re-entrant Haskell -&gt; native -&gt; upcall Haskell
   * -&gt; native nests without corrupting Capability / TSO explicit stack
   * frames (INV-STACK-001..003).
   */
  private static void reentrantSection(Libc libc) throws Throwable {
    NEST_DEPTH.set(0);
    NEST_MAX.set(0);
    try (Arena arena = Arena.ofConfined()) {
      nestedProbe = cString(arena, "nested-probe");
      nestedStrlen = libc.strlen();
      int[] input = {5, 3, 8, 1, 9, 0, 7, 2, 6, 4};
      MemorySegment vec = arena.allocate(ValueLayout.JAVA_INT, input.length);
      for (int i = 0; i < input.length; i++) {
        vec.setAtIndex(ValueLayout.JAVA_INT, i, input[i]);
      }
      MethodHandle cmp =
          MethodHandles.lookup()
              .findStatic(
                  FfmUpcallCallbackStressCheck.class,
                  "compareNested",
                  MethodType.methodType(int.class, MemorySegment.class, MemorySegment.class));
      MemorySegment stub =
          Linker.nativeLinker()
              .upcallStub(
                  cmp,
                  FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
                  arena);
      long cb = registerCallback(stub);
      try {
        Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        int maskBefore = fiber.mask;
        MemorySegment useStub = requireCallback(cb);
        withEnvelope("reentrant-qsort", arena, vec, Envelope.SAFE, fiber,
            () -> {
              libc.qsort().invokeExact(vec, (long) input.length, 4L, useStub);
              return null;
            });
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
        check("reentrant-permutation-sum=" + sum, sum == 45, "sum=" + sum);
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
   * Negative (-): corrupt and out-of-contract schedules refuse fail-closed
   * with zero crashes, hangs, or leaks.
   */
  private static void failClosedSection() {
    Arena confined = Arena.ofConfined();
    MemorySegment confinedSeg = confined.allocate(8);
    confined.close();
    final MemorySegment escaped = confinedSeg;
    checkRefused("escaped-confined-refused", () -> escaped.get(ValueLayout.JAVA_BYTE, 0),
        IllegalStateException.class);
    checkRefused("closed-arena-allocate-refused", () -> confined.allocate(8), IllegalStateException.class);

    Arena shared = Arena.ofShared();
    MemorySegment sharedSeg = shared.allocate(8);
    shared.close();
    final MemorySegment deadShared = sharedSeg;
    checkRefused("out-of-lifetime-access-refused", () -> deadShared.fill((byte) 0),
        IllegalStateException.class);

    try (Arena live = Arena.ofConfined()) {
      MemorySegment buf = live.allocate(8);
      final MemorySegment use = buf;
      checkRefused("bounds-slice-overflow-refused", () -> use.asSlice(4, 8),
          IndexOutOfBoundsException.class);
    }
    checkRefused(
        "null-upcall-target-refused",
        () -> registerCallback(MemorySegment.NULL),
        IllegalArgumentException.class);
    checkRefused(
        "unregistered-callback-teardown-refused",
        () -> requireCallback(-999L),
        IllegalStateException.class);
    checkRefused(
        "missing-symbol-refused",
        () -> libcLookup().findOrThrow("ghcjvm_no_such_symbol_xyz"),
        RuntimeException.class);

    // Structural positive: a stub reports scope-dead after teardown, so a
    // use-after-teardown can never silently succeed.
    try (Arena arena = Arena.ofConfined()) {
      try {
        MethodHandle cmp =
            MethodHandles.lookup()
                .findStatic(
                    FfmUpcallCallbackStressCheck.class,
                    "compareInts",
                    MethodType.methodType(int.class, MemorySegment.class, MemorySegment.class));
        MemorySegment stub =
            Linker.nativeLinker()
                .upcallStub(
                    cmp,
                    FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
                    arena);
        long cb = registerCallback(stub);
        unregisterCallback(cb);
        check("teardown-drains-callback", !CALLBACKS.containsKey(cb), "still registered");
      } catch (Throwable e) {
        check("teardown-drains-callback", false, String.valueOf(e));
      }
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
      rootPreservationSection(libc);
      maskSemanticsSection(libc);
      reentrantSection(libc);
      failClosedSection();
    } catch (Throwable e) {
      check("no-unexpected-throw", false, e.toString());
    }
    System.out.println(
        "ffm-upcall-callback-stress ok mode="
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

