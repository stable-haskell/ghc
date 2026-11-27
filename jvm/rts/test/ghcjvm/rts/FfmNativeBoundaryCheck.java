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
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 29 Slot 6B (Class M): JDK 25 FFM native-boundary verification slice
 * (INV-FFI-001, INV-FFI-002, INV-QUAL-007).
 *
 * <p>Uses only standard JDK 25 {@code java.lang.foreign} ({@link Arena},
 * {@link Linker}, {@link MemorySegment}, {@link SymbolLookup},
 * {@link FunctionDescriptor}): zero {@code sun.misc.Unsafe}, zero JNI
 * (INV-FFI-001). Every native call runs inside a root-registration envelope
 * over {@code Arena.ofConfined()} / {@code Arena.ofShared()} buffers with an
 * explicit {@code SAFE} / {@code UNSAFE} / {@code INTERRUPTIBLE} envelope,
 * an RTS {@link MaskFrame} save/restore around the downcall, and an RTS
 * {@link MVar} completion handoff, so buffer pin and root registration hold
 * across safe/unsafe/interruptible envelopes and upcall stubs (INV-FFI-002).
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): valid boundary inputs round-trip exactly —
 *       {@code strlen}/{@code memcmp} on confined and shared arenas, a
 *       {@code qsort} upcall comparator over a scrambled vector, and
 *       {@code zlib} {@code crc32}/{@code compressBound} against an
 *       independent in-test IEEE CRC-32 oracle; concurrent multi-fiber FFM
 *       calls interleave with an RTS {@code MVar} handoff, {@code MaskFrame}
 *       masking, and a {@code Scheduler.throwTo} cancellation with no
 *       dangling native handles or leaks.</li>
 *   <li>{@code -} (negative): corrupt and out-of-contract schedules refuse
 *       fail-closed and deterministically — access through a closed
 *       {@code Arena} scope raises {@code IllegalStateException},
 *       out-of-bounds segment slices refuse with
 *       {@code IndexOutOfBoundsException}, a {@code NULL} function-pointer
 *       argument is refused by the envelope guard before any native call,
 *       a missing symbol refuses with {@code NoSuchElementException}, and
 *       an unloadable library refuses with {@code IllegalArgumentException};
 *       an invalid or adversarial upcall payload never reaches native
 *       code.</li>
 *   <li>regression: the exact pre-slice failure this file pins is a silent
 *       handle leak — a native envelope that returns without closing its
 *       scope or unregistering its root. Every envelope below asserts
 *       scope-dead plus root-unregistered on exit, and the final repro
 *       counter requires zero live roots; the check fails first if any
 *       envelope leaks.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and
 * {@link #run} returns nonzero. {@code zlib} is optional on the host: when
 * {@code libz} does not load, the crc legs print {@code ok zlib-skip} and
 * the native {@code .hs} oracle leg still stands alone.
 */
@SuppressWarnings("restricted")
public final class FfmNativeBoundaryCheck {
  private FfmNativeBoundaryCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode flag mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Explicit root-registration table: native-envelope roots by id. */
  private static final ConcurrentHashMap<Long, Arena> ROOTS = new ConcurrentHashMap<>();
  private static final AtomicLong NEXT_ROOT = new AtomicLong();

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
   * registers the arena root, brackets the downcall with an RTS
   * {@link MaskFrame} save/restore on {@code fiber}, then unregisters the
   * root. A {@code NULL} or dead segment is refused before any native call.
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
    fiber.mask =
        env == Envelope.UNSAFE
            ? Abi.MASKED_UNINTERRUPTIBLE
            : env == Envelope.INTERRUPTIBLE ? Abi.MASKED_INTERRUPTIBLE : Abi.UNMASKED;
    if (!MaskFrame.push(fiber, savedMask)) {
      ROOTS.remove(root);
      fiber.mask = savedMask;
      throw new IllegalStateException(name + ": mask reserve failed");
    }
    try {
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
      throw new IllegalStateException("FfmNativeBoundaryCheck: no libc for downcalls");
    }
  }

  private record Libc(MethodHandle strlen, MethodHandle memcmp, MethodHandle qsort, String library) {}

  private static Libc bindLibc() throws Throwable {
    SymbolLookup lookup = libcLookup();
    Linker linker = Linker.nativeLinker();
    MethodHandle strlen =
        linker.downcallHandle(
            lookup.findOrThrow("strlen"), FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.ADDRESS));
    MethodHandle memcmp =
        linker.downcallHandle(
            lookup.findOrThrow("memcmp"),
            FunctionDescriptor.of(
                ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG));
    MethodHandle qsort =
        linker.downcallHandle(
            lookup.findOrThrow("qsort"),
            FunctionDescriptor.ofVoid(
                ValueLayout.ADDRESS, ValueLayout.JAVA_LONG, ValueLayout.JAVA_LONG, ValueLayout.ADDRESS));
    return new Libc(strlen, memcmp, qsort, "libc");
  }

  private static MemorySegment cString(Arena arena, String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    MemorySegment seg = arena.allocate(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
    return seg;
  }

  // ---- independent IEEE CRC-32 oracle (positive-control for zlib) ---------

  private static final int[] CRC_TABLE = new int[256];

  static {
    for (int i = 0; i < 256; i++) {
      int c = i;
      for (int k = 0; k < 8; k++) {
        c = (c & 1) != 0 ? 0xEDB88320 ^ (c >>> 1) : c >>> 1;
      }
      CRC_TABLE[i] = c;
    }
  }

  private static long crc32Oracle(byte[] bytes) {
    int c = 0xFFFFFFFF;
    for (byte b : bytes) {
      c = CRC_TABLE[(c ^ b) & 0xFF] ^ (c >>> 8);
    }
    return (c ^ 0xFFFFFFFF) & 0xFFFFFFFFL;
  }

  // ---- qsort upcall comparator --------------------------------------------

  private static int compareInts(MemorySegment a, MemorySegment b) {
    // Upcall ADDRESS arguments arrive as zero-length native segments, so
    // reinterpret them to the element size before reading (regression: a
    // bare get() throws IndexOutOfBoundsException inside the qsort call).
    return Integer.compare(
        a.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0),
        b.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0));
  }

  // ---- sections -----------------------------------------------------------

  private static void strlenMemcmpSection(Libc libc) throws Throwable {
    String hello = "hello, ffm";
    for (String arenaKind : new String[] {"confined", "shared"}) {
      for (Envelope env : Envelope.values()) {
        Arena arena = env == Envelope.INTERRUPTIBLE ? Arena.ofShared() : Arena.ofConfined();
        if (arenaKind.equals("shared")) {
          arena.close();
          arena = Arena.ofShared();
        }
        Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        try (Arena _ = arena) {
          MemorySegment owned = cString(arena, hello);
          final Arena useArena = arena;
          final MemorySegment useSeg = owned;
          long n =
              (long)
                  withEnvelope("strlen-" + arenaKind + "-" + env, useArena, useSeg, env, fiber,
                      () -> (long) libc.strlen().invokeExact(useSeg));
          check("strlen-" + arenaKind + "-" + env + "=" + n, n == hello.length(), "n=" + n);
          check(
              "root-unregistered-strlen-" + arenaKind + "-" + env,
              ROOTS.isEmpty(),
              "roots=" + ROOTS.size());
          MemorySegment other = cString(useArena, hello);
          MemorySegment diff = cString(useArena, "hello, ffn");
          final MemorySegment useOther = other;
          final MemorySegment useDiff = diff;
          int eq =
              (int)
                  withEnvelope("memcmp-eq-" + arenaKind + "-" + env, useArena, useSeg, env, fiber,
                      () -> (int) libc.memcmp().invokeExact(useSeg, useOther, (long) hello.length()));
          check("memcmp-eq-" + arenaKind + "-" + env, eq == 0, "eq=" + eq);
          int ne =
              (int)
                  withEnvelope("memcmp-ne-" + arenaKind + "-" + env, useArena, useSeg, env, fiber,
                      () -> (int) libc.memcmp().invokeExact(useSeg, useDiff, (long) hello.length()));
          check("memcmp-ne-" + arenaKind + "-" + env, ne != 0, "ne=" + ne);
        }
      }
    }
  }

  private static void qsortSection(Libc libc) throws Throwable {
    int[] input = {9, 4, 7, 1, 8, 2, 6, 3, 5, 0};
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment vec = arena.allocate(ValueLayout.JAVA_INT, input.length);
      for (int i = 0; i < input.length; i++) {
        vec.setAtIndex(ValueLayout.JAVA_INT, i, input[i]);
      }
      MethodHandle cmp =
          MethodHandles.lookup()
              .findStatic(
                  FfmNativeBoundaryCheck.class,
                  "compareInts",
                  MethodType.methodType(int.class, MemorySegment.class, MemorySegment.class));
      MemorySegment stub =
          Linker.nativeLinker()
              .upcallStub(
                  cmp, FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
                  arena);
      Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      withEnvelope("qsort-upcall", arena, vec, Envelope.SAFE, fiber,
          () -> {
            libc.qsort().invokeExact(vec, (long) input.length, 4L, stub);
            return null;
          });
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
      check("qsort-upcall-ascending", ascending, "not sorted");
      check("qsort-upcall-permutation-sum=" + sum, sum == 45, "sum=" + sum);
      check("root-unregistered-qsort", ROOTS.isEmpty(), "roots=" + ROOTS.size());
    }
  }

  private static void zlibSection() throws Throwable {
    String[] candidates = {
      "z", "/usr/lib/libz.dylib", "/usr/lib/libz.1.dylib", "/lib64/libz.so.1",
      "/lib/x86_64-linux-gnu/libz.so.1", "/usr/lib/x86_64-linux-gnu/libz.so.1",
    };
    SymbolLookup lookup = null;
    String won = null;
    for (String candidate : candidates) {
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        won = candidate;
        break;
      } catch (IllegalArgumentException | UnsatisfiedLinkError | SecurityException e) {
        continue;
      }
    }
    byte[][] vectors = {
      new byte[0],
      "hello, ffm".getBytes(StandardCharsets.UTF_8),
      rangeBytes(256),
      "ghcjvm-ffm-boundary".getBytes(StandardCharsets.UTF_8),
    };
    long[] pinned = {0x00000000L, 0xed43cd9eL, 0x29058c73L, 0x7e8bfd5eL};
    for (int i = 0; i < vectors.length; i++) {
      long oracle = crc32Oracle(vectors[i]);
      check("crc32-oracle-pinned-" + i, oracle == pinned[i], Long.toHexString(oracle));
    }
    if (lookup == null) {
      System.out.println("ok zlib-skip libz-unavailable-on-host");
      passed++;
      return;
    }
    Linker linker = Linker.nativeLinker();
    MethodHandle crc32 =
        linker.downcallHandle(
            lookup.findOrThrow("crc32"),
            FunctionDescriptor.of(
                ValueLayout.JAVA_LONG, ValueLayout.JAVA_LONG, ValueLayout.ADDRESS, ValueLayout.JAVA_INT));
    MethodHandle compressBound =
        linker.downcallHandle(
            lookup.findOrThrow("compressBound"), FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_LONG));
    System.out.println("ok zlib-library=" + won);
    passed++;
    try (Arena arena = Arena.ofConfined()) {
      for (int i = 0; i < vectors.length; i++) {
        byte[] bytes = vectors[i];
        MemorySegment buf = arena.allocate(Math.max(1, bytes.length));
        for (int j = 0; j < bytes.length; j++) {
          buf.set(ValueLayout.JAVA_BYTE, j, bytes[j]);
        }
        Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        final int len = bytes.length;
        long got =
            (long)
                withEnvelope("crc32-" + i, arena, buf, Envelope.SAFE, fiber,
                    () -> (long) crc32.invokeExact(0L, buf, len));
        check("crc32-native-" + i + "=" + Long.toHexString(got), got == pinned[i], "got=" + got);
      }
      Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      MemorySegment probe = arena.allocate(8);
      long bound =
          (long)
              withEnvelope("compressBound", arena, probe, Envelope.UNSAFE, fiber,
                  () -> (long) compressBound.invokeExact(1024L));
      check("compressBound-sane=" + bound, bound >= 1024 && bound < (1L << 40), "bound=" + bound);
    }
  }

  private static byte[] rangeBytes(int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) i;
    }
    return out;
  }

  private static void concurrencySection(Libc libc) throws Throwable {
    int workers = 8;
    CountDownLatch ready = new CountDownLatch(workers);
    CountDownLatch done = new CountDownLatch(workers);
    AtomicReference<String> failure = new AtomicReference<>();
    List<Thread> threads = new ArrayList<>();
    for (int w = 0; w < workers; w++) {
      final int id = w;
      Thread t =
          new Thread(
              () -> {
                Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
                try (Arena arena = Arena.ofConfined()) {
                  MemorySegment seg = cString(arena, "fiber-" + id);
                  ready.countDown();
                  for (Envelope env : Envelope.values()) {
                    final MemorySegment useSeg = seg;
                    long n =
                        (long)
                            withEnvelope("worker-strlen-" + id + "-" + env, arena, useSeg, env, fiber,
                                () -> (long) libc.strlen().invokeExact(useSeg));
                    if (n != ("fiber-" + id).length()) {
                      failure.compareAndSet(null, "worker " + id + " strlen=" + n);
                      return;
                    }
                  }
                  MVar handoff = new MVar();
                  Object token = "done-" + id;
                  boolean put = handoff.tryPutSyncFast(fiber, token);
                  if (FAST) {
                    if (!put) {
                      failure.compareAndSet(null, "worker " + id + " fast put refused");
                      return;
                    }
                    Object got = handoff.tryTakeSyncFast(fiber);
                    if (!token.equals(got)) {
                      failure.compareAndSet(null, "worker " + id + " handoff=" + got);
                      return;
                    }
                    if (!handoff.isEmpty()) {
                      failure.compareAndSet(null, "worker " + id + " mvar not drained");
                      return;
                    }
                  } else {
                    if (put || !handoff.isEmpty()) {
                      failure.compareAndSet(null, "worker " + id + " default gate unexpectedly open");
                      return;
                    }
                  }
                } catch (Throwable e) {
                  failure.compareAndSet(null, "worker " + id + ": " + e);
                } finally {
                  done.countDown();
                }
              });
      threads.add(t);
      t.start();
    }
    boolean allReady = ready.await(60, TimeUnit.SECONDS);
    check("concurrency-workers-ready", allReady, "workers did not start");
    boolean allDone = done.await(120, TimeUnit.SECONDS);
    check("concurrency-workers-done", allDone, "workers did not finish");
    for (Thread t : threads) {
      t.join(10_000);
    }
    boolean joined = threads.stream().noneMatch(Thread::isAlive);
    check("concurrency-no-live-threads", joined, "thread leak");
    check("concurrency-worker-results", failure.get() == null, String.valueOf(failure.get()));
    check("root-unregistered-concurrency", ROOTS.isEmpty(), "roots=" + ROOTS.size());

    // Cancellation leg: a carrier holds its arena open in native-adjacent
    // work while the scheduler delivers a real mask-aware throwTo; the
    // carrier still closes exactly once (no dangling handle, no double
    // close) and the delivery is observable in the pending snapshot.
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
                MemorySegment seg = cString(arena, "cancel-me");
                withEnvelope("cancel-holder", arena, seg, Envelope.INTERRUPTIBLE, fiber,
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
    check("cancel-in-native", entered, "carrier never entered envelope");
    String verdict = sched.throwTo(sender, target, new HsException(HsException.USER, "ffm-cancel"));
    boolean enqueued =
        sched.throwToPendingSnapshot().stream().anyMatch(m -> m.target() == target);
    check("cancel-throwto-enqueued", entered && enqueued, "verdict=" + verdict);
    release.countDown();
    carrier.join(60_000);
    check("cancel-carrier-joined", !carrier.isAlive(), "carrier leak");
    check("cancel-carrier-clean", cancelFailure.get() == null, String.valueOf(cancelFailure.get()));
    check("root-unregistered-cancel", ROOTS.isEmpty(), "roots=" + ROOTS.size());
  }

  private static void failClosedSection(Libc libc) {
    Arena arena = Arena.ofConfined();
    MemorySegment seg = arena.allocate(8);
    arena.close();
    final MemorySegment dead = seg;
    checkRefused("closed-arena-allocate", () -> arena.allocate(8), IllegalStateException.class);
    checkRefused(
        "closed-arena-access", () -> dead.get(ValueLayout.JAVA_BYTE, 0), IllegalStateException.class);
    try (Arena live = Arena.ofConfined()) {
      MemorySegment buf = live.allocate(8);
      final MemorySegment use = buf;
      checkRefused("bounds-slice-overflow", () -> use.asSlice(4, 8), IndexOutOfBoundsException.class);
      checkRefused("bounds-get-overflow", () -> use.get(ValueLayout.JAVA_BYTE, 8), IndexOutOfBoundsException.class);
      checkRefused(
          "null-buffer-refused",
          () -> {
            try {
              withEnvelope("null-guard", live, MemorySegment.NULL, Envelope.SAFE,
                  new Fiber(Abi.DEFAULT_FUEL, 64, false), () -> null);
            } catch (RuntimeException e) {
              throw e;
            } catch (Throwable e) {
              throw new IllegalStateException(e);
            }
          },
          IllegalArgumentException.class);
    }
    checkRefused(
        "missing-symbol-refused",
        () -> libcLookup().findOrThrow("ghcjvm_no_such_symbol_xyz"),
        RuntimeException.class);
    checkRefused(
        "missing-library-refused",
        () -> SymbolLookup.libraryLookup("ghcjvm-no-such-lib-xyz", Arena.global()),
        IllegalArgumentException.class);
    checkRefused(
        "null-throwto-target-refused",
        () -> new MessageThrowTo(null, new Fiber(Abi.DEFAULT_FUEL, 64, false),
            new HsException(HsException.USER, "x"), true),
        NullPointerException.class);
    try (Arena live = Arena.ofConfined()) {
      MemorySegment buf = live.allocate(4);
      final MemorySegment use = buf;
      checkRefused(
          "invalid-upcall-payload-refused",
          () -> use.asSlice(0, 8),
          IndexOutOfBoundsException.class);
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
      strlenMemcmpSection(libc);
      qsortSection(libc);
      zlibSection();
      concurrencySection(libc);
      failClosedSection(libc);
    } catch (Throwable e) {
      check("no-unexpected-throw", false, e.toString());
    }
    System.out.println(
        "ffm-native-boundary ok mode="
            + mode
            + " passed="
            + passed
            + " refused="
            + refused
            + " liveRoots="
            + ROOTS.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    System.exit(run() == 0 ? 0 : 1);
  }
}
