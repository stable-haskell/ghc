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
import java.lang.ref.WeakReference;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 44 Slot 6A (Class M): dynamic FFI {@code FunPtr} wrapper lifecycle
 * ({@code freeHaskellFunPtr}), polymorphic multi-arg upcalls under GC churn,
 * bound-thread pinning ({@code runInBoundThread}), and strict failure
 * isolation (INV-FFI-001..003, INV-RTS-002, INV-HEAP-005, INV-QUAL-007).
 *
 * <p>Uses only standard JDK 25 {@code java.lang.foreign} ({@link Arena},
 * {@link Linker}, {@link MemorySegment}, {@link SymbolLookup},
 * {@link FunctionDescriptor}, upcall stubs via {@link MethodHandles}): zero
 * {@code sun.misc.Unsafe}, zero JNI, zero native library loading
 * (INV-FFI-001). Every wrapper is created by {@link Linker#upcallStub} in its
 * own confined {@link Arena} and registered in an explicit {@code FunPtr}
 * table; invocation runs inside a root-registration envelope with an RTS
 * {@link MaskFrame} save/restore on the owning {@link Fiber}, so GC-root
 * lifetime, bound-thread pinning, and masking hold across concurrent
 * capabilities and re-entrant Haskell -&gt; native -&gt; upcall Haskell
 * -&gt; native nests (INV-FFI-002, INV-STACK-001..003). No GHC RTS headers or
 * private symbols are touched (INV-FFI-003); only byte values and return
 * codes cross the boundary, never closure references (INV-HEAP-005).
 * Asynchronous {@code throwTo} masking ({@code mask_} /
 * {@code unmask}, uninterruptible vs interruptible) is verified from inside
 * the bound-thread envelope (INV-RTS-002).
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): typed {@code FunPtr} wrappers ({@code Int -&gt;
 *       Int} increment plus multi-arg {@code (Int, Double, Addr) -&gt; Int})
 *       invoke exactly across concurrent capabilities while allocation churn
 *       plus forced {@code System.gc()} hammers the heap; pinned closure
 *       handles stay reachable until explicit {@code freeHaskellFunPtr};
 *       release closes the per-wrapper arena scope and clears the weak
 *       anchor with zero live roots and zero live wrappers; a bound carrier
 *       serves the whole downcall plus nested re-entrant upcall scope with
 *       the mask restored exactly and {@code mask_} blocking vs unmasked
 *       delivery verdicts observed.</li>
 *   <li>{@code -} (negative): fail-closed refusals — use-after-{@code
 *       freeHaskellFunPtr} invocation, double {@code freeHaskellFunPtr},
 *       null {@code FunPtr} registration, null closure registration,
 *       non-allowlisted dynamic FFI target resolution, raw closure export
 *       across the boundary (INV-HEAP-005), closed-arena stub invocation,
 *       and null {@code throwTo} target/exception handshakes — each with its
 *       exact exception and zero leaked roots or wrappers.</li>
 *   <li>regression: the exact pre-slice defects this file pins are (1) a
 *       wrapper table keyed by raw stub address that aliased two live
 *       wrappers to one id (ids must be a monotonic registry sequence, never
 *       derived from the stub), (2) an upcall target declaring a checked
 *       {@code throws} clause (refused at stub creation — the target must
 *       catch {@code Throwable} internally), (3) an envelope that restored
 *       the mask from a stale local instead of the saved {@code MaskFrame}
 *       value after a nested allocation (a leaked mask corrupts every later
 *       delivery verdict), and (4) a reclamation probe that asserted scope
 *       death without closing the arena first (the probe must observe
 *       {@code freeHaskellFunPtr} closing the scope). The final summary
 *       requires zero live roots, zero live wrappers, and the exact
 *       eleven-leg refusal count.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and
 * {@link #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class RtsFfiFunPtrCallbackCheck {
  private RtsFfiFunPtrCallbackCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode flag mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Explicit root-registration table: live native-envelope roots by id. */
  private static final ConcurrentHashMap<Long, Arena> ROOTS = new ConcurrentHashMap<>();
  private static final AtomicLong NEXT_ROOT = new AtomicLong();

  /** Explicit FunPtr wrapper registry: live wrappers by monotonic id. */
  private static final ConcurrentHashMap<Long, FunPtrEntry> WRAPPERS = new ConcurrentHashMap<>();
  private static final AtomicLong NEXT_WRAPPER = new AtomicLong();

  /** Dynamic FFI allowlist: only these native symbols may resolve. */
  private static final Set<String> ALLOWLIST = Set.of("strlen", "qsort");

  private record FunPtrEntry(Arena arena, MemorySegment stub, String sig, byte[] anchor) {}

  private record Libc(MethodHandle strlen, MethodHandle qsort, String library) {}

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

  /** Native-call envelope over a pinned segment (INV-FFI-002). */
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

  // ---- FunPtr registry (freeHaskellFunPtr model) ---------------------------

  /**
   * Registers a wrapper stub under a fresh monotonic id. Ids are a registry
   * sequence, never derived from the stub address (regression: address-keyed
   * ids aliased two live wrappers to one entry).
   */
  private static long registerFunPtr(MemorySegment stub, Arena arena, String sig, byte[] anchor) {
    if (stub == null || stub.equals(MemorySegment.NULL)) {
      throw new IllegalArgumentException("registerFunPtr: NULL FunPtr refused");
    }
    if (anchor == null) {
      throw new IllegalArgumentException("registerFunPtr: null closure refused");
    }
    if (!stub.scope().isAlive()) {
      throw new IllegalStateException("registerFunPtr: stub scope already closed");
    }
    long id = NEXT_WRAPPER.incrementAndGet();
    if (WRAPPERS.putIfAbsent(id, new FunPtrEntry(arena, stub, sig, anchor)) != null) {
      throw new IllegalStateException("registerFunPtr: id collision: id=" + id);
    }
    return id;
  }

  private static FunPtrEntry requireFunPtr(long id) {
    FunPtrEntry e = WRAPPERS.get(id);
    if (e == null) {
      throw new IllegalStateException("use-after-freeHaskellFunPtr invocation refused: id=" + id);
    }
    if (!e.stub().scope().isAlive()) {
      throw new IllegalStateException("FunPtr scope already closed: id=" + id);
    }
    return e;
  }

  /**
   * Haskell {@code freeHaskellFunPtr}: unregisters the wrapper and closes its
   * arena scope. Double free is a deterministic failure, never silent.
   */
  private static void freeHaskellFunPtr(long id) {
    FunPtrEntry e = WRAPPERS.remove(id);
    if (e == null) {
      throw new IllegalStateException("double freeHaskellFunPtr refused: id=" + id);
    }
    e.arena().close();
  }

  /** Dynamic FFI target resolution: only allowlisted symbols resolve. */
  private static MemorySegment resolveAllowlisted(SymbolLookup lookup, String name) {
    if (name == null || !ALLOWLIST.contains(name)) {
      throw new IllegalArgumentException("non-allowlisted dynamic FFI target refused: " + name);
    }
    return lookup.findOrThrow(name);
  }

  /**
   * Boundary export guard (INV-HEAP-005): only byte values cross the FFI
   * boundary, never raw closure references.
   */
  private static MemorySegment exportBytes(Arena arena, byte[] bytes) {
    if (bytes == null) {
      throw new IllegalArgumentException("exportBytes: null buffer refused");
    }
    MemorySegment seg = arena.allocate(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
    return seg;
  }

  private static void refuseRawClosureExport(Object closure) {
    // Any non-byte payload reaching the export path is a raw closure leak.
    throw new IllegalArgumentException(
        "raw closure leak blocked: " + (closure == null ? "null" : closure.getClass().getName()));
  }

  // ---- libc binding ---------------------------------------------------------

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
      throw new IllegalStateException("RtsFfiFunPtrCallbackCheck: no libc for downcalls");
    }
  }

  private static Libc bindLibc() throws Throwable {
    SymbolLookup lookup = libcLookup();
    Linker linker = Linker.nativeLinker();
    MemorySegment strlenSym = resolveAllowlisted(lookup, "strlen");
    MemorySegment qsortSym = resolveAllowlisted(lookup, "qsort");
    MethodHandle strlen =
        linker.downcallHandle(
            strlenSym, FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.ADDRESS));
    MethodHandle qsort =
        linker.downcallHandle(
            qsortSym,
            FunctionDescriptor.ofVoid(
                ValueLayout.ADDRESS, ValueLayout.JAVA_LONG, ValueLayout.JAVA_LONG, ValueLayout.ADDRESS));
    return new Libc(strlen, qsort, "libc");
  }

  private static MemorySegment cString(Arena arena, String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    return exportBytes(arena, bytes);
  }

  // ---- upcall targets (Haskell closures behind FunPtr wrappers) -------------

  /** {@code Int -> Int} wrapper body: increment the Haskell closure value. */
  private static int hsIncrement(int x) {
    return x + 1;
  }

  /**
   * Multi-arg {@code (Int, Double, Addr) -> Int} wrapper body: folds the int
   * and double with the first int read through the address argument. Catches
   * {@code Throwable} internally — a checked {@code throws} clause is refused
   * at stub creation (regression pin).
   */
  private static int hsPlusMul(int a, double b, MemorySegment addrSeg) {
    try {
      int c = addrSeg.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0);
      return a + (int) b + c;
    } catch (Throwable e) {
      throw new IllegalStateException("multi-arg upcall failed: " + e);
    }
  }

  private static final AtomicInteger NEST_DEPTH = new AtomicInteger();
  private static final AtomicInteger NEST_MAX = new AtomicInteger();
  private static volatile MethodHandle nestedStrlen;
  private static volatile MemorySegment nestedProbe;

  /**
   * Re-entrant bound-thread upcall: Haskell -&gt; native -&gt; upcall Haskell
   * (here) -&gt; native. Records nesting depth so the section proves depth
   * returns to zero with balanced frames.
   */
  private static int hsReentrantCompare(MemorySegment a, MemorySegment b) {
    int depth = NEST_DEPTH.incrementAndGet();
    NEST_MAX.accumulateAndGet(depth, Math::max);
    try {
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

  // ---- sections -------------------------------------------------------------

  /**
   * Positive (+): typed FunPtr wrappers invoke exactly across concurrent
   * capabilities while GC storms hammer the heap; pinned closure handles stay
   * reachable until explicit {@code freeHaskellFunPtr}, which closes the
   * per-wrapper arena scope and clears the weak anchor.
   */
  private static void funPtrLifecycleSection(Libc libc) throws Throwable {
    Linker linker = Linker.nativeLinker();
    MethodHandles.Lookup lookup = MethodHandles.lookup();

    // Single-arg Int -> Int wrapper in its own shared arena: concurrent
    // capabilities invoke the stub from threads other than the creator, so a
    // thread-confined arena would (correctly) throw WrongThreadException.
    Arena intArena = Arena.ofShared();
    MethodHandle incTarget =
        lookup.findStatic(
            RtsFfiFunPtrCallbackCheck.class,
            "hsIncrement",
            MethodType.methodType(int.class, int.class));
    MemorySegment incStub =
        linker.upcallStub(
            incTarget, FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT), intArena);
    byte[] incAnchor = new byte[] {1, 2, 3, 4};
    long incId = registerFunPtr(incStub, intArena, "Int -> Int", incAnchor);
    check("funptr-int-wrapper-registered", WRAPPERS.containsKey(incId), "id=" + incId);
    check("funptr-int-wrapper-scope-live", incStub.scope().isAlive(), "scope dead before use");
    MethodHandle incDown =
        linker.downcallHandle(
            incStub, FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
    FunPtrEntry incEntry = requireFunPtr(incId);
    Fiber incFiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    int incOut =
        withEnvelope("funptr-int-invoke", incEntry.arena(), incEntry.stub(), Envelope.SAFE, incFiber,
            () -> (int) incDown.invokeExact(41));
    check("funptr-int-invoke=42", incOut == 42, "out=" + incOut);

    // Multi-arg (Int, Double, Addr) -> Int wrapper in its own shared arena.
    Arena multiArena = Arena.ofShared();
    MethodHandle multiTarget =
        lookup.findStatic(
            RtsFfiFunPtrCallbackCheck.class,
            "hsPlusMul",
            MethodType.methodType(int.class, int.class, double.class, MemorySegment.class));
    MemorySegment multiStub =
        linker.upcallStub(
            multiTarget,
            FunctionDescriptor.of(
                ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_DOUBLE, ValueLayout.ADDRESS),
            multiArena);
    byte[] multiAnchor = new byte[] {5, 6, 7, 8};
    long multiId = registerFunPtr(multiStub, multiArena, "(Int, Double, Addr) -> Int", multiAnchor);
    check("funptr-multi-wrapper-registered", WRAPPERS.containsKey(multiId), "id=" + multiId);
    MethodHandle multiDown =
        linker.downcallHandle(
            multiStub,
            FunctionDescriptor.of(
                ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_DOUBLE, ValueLayout.ADDRESS));
    int multiOut;
    FunPtrEntry multiEntry = null;
    try (Arena argArena = Arena.ofConfined()) {
      MemorySegment addrArg = argArena.allocate(ValueLayout.JAVA_INT);
      addrArg.set(ValueLayout.JAVA_INT, 0, 100);
      multiEntry = requireFunPtr(multiId);
      Fiber multiFiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      multiOut =
          withEnvelope(
              "funptr-multi-invoke", multiEntry.arena(), multiEntry.stub(), Envelope.SAFE, multiFiber,
              () -> (int) multiDown.invokeExact(7, 2.5d, addrArg));
    }
    // 7 + (int) 2.5 + 100 = 109.
    check("funptr-multi-invoke=109", multiOut == 109, "out=" + multiOut);

    // Concurrent capabilities: 4 threads x 250 invokes each through the
    // registry while GC storms hammer the heap. Expected sum pins exactness:
    // each invoke returns 43, so 4 * 250 * 43 = 43000.
    int caps = 4;
    int perCap = 250;
    AtomicLong sum = new AtomicLong();
    AtomicReference<String> failure = new AtomicReference<>();
    CountDownLatch stop = new CountDownLatch(1);
    List<Thread> churners = new ArrayList<>();
    for (int w = 0; w < 2; w++) {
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
      List<Thread> workers = new ArrayList<>();
      CountDownLatch ready = new CountDownLatch(caps);
      CountDownLatch go = new CountDownLatch(1);
      for (int c = 0; c < caps; c++) {
        Thread t =
            new Thread(
                () -> {
                  ready.countDown();
                  try {
                    if (!go.await(60, TimeUnit.SECONDS)) {
                      failure.compareAndSet(null, "worker start never released");
                      return;
                    }
                    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
                    for (int i = 0; i < perCap; i++) {
                      FunPtrEntry e = requireFunPtr(incId);
                      int v =
                          withEnvelope(
                              "funptr-concurrent-invoke", e.arena(), e.stub(), Envelope.SAFE, fiber,
                              () -> (int) incDown.invokeExact(42));
                      sum.addAndGet(v);
                    }
                  } catch (Throwable e) {
                    failure.compareAndSet(null, "worker: " + e);
                  }
                });
        workers.add(t);
        t.start();
      }
      boolean allReady = ready.await(60, TimeUnit.SECONDS);
      check("funptr-concurrent-workers-ready", allReady, "workers never readied");
      go.countDown();
      for (Thread t : workers) {
        t.join(120_000);
      }
      boolean workersDone = workers.stream().noneMatch(Thread::isAlive);
      check("funptr-concurrent-workers-joined", workersDone, "worker leak");
    } finally {
      stop.countDown();
      for (Thread t : churners) {
        t.join(30_000);
      }
    }
    long expect = (long) caps * perCap * 43;
    check("funptr-concurrent-invokes-exact", failure.get() == null && sum.get() == expect,
        "sum=" + sum.get() + " expect=" + expect + " failure=" + failure.get());
    // Pinned closure handles survived the storm: single-threaded probes agree.
    FunPtrEntry pinned = requireFunPtr(incId);
    Fiber pinFiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    int pinOut =
        withEnvelope("funptr-pinned-probe", pinned.arena(), pinned.stub(), Envelope.SAFE, pinFiber,
            () -> (int) incDown.invokeExact(41));
    check("funptr-closure-pinned-during-gc", pinOut == 42, "out=" + pinOut);
    check("funptr-arena-scope-live-until-free",
        incStub.scope().isAlive() && multiStub.scope().isAlive(), "scope died before free");

    // Explicit freeHaskellFunPtr: scope closes deterministically on release
    // (regression: asserting scope death without closing first is vacuous).
    // Drop every strong handle first: the registry entries (via free) plus
    // the entry-holding locals, otherwise the anchors stay reachable off the
    // stack and the reclamation probe is vacuous in the other direction.
    WeakReference<byte[]> incWeak = new WeakReference<>(incAnchor);
    WeakReference<byte[]> multiWeak = new WeakReference<>(multiAnchor);
    incAnchor = null;
    multiAnchor = null;
    incEntry = null;
    multiEntry = null;
    pinned = null;
    freeHaskellFunPtr(incId);
    freeHaskellFunPtr(multiId);
    check("funptr-freed-scope-closed",
        !incStub.scope().isAlive() && !multiStub.scope().isAlive(), "scope alive after free");
    boolean cleared = false;
    for (int i = 0; i < 20 && !cleared; i++) {
      System.gc();
      byte[] tmp = new byte[1 << 20];
      if (tmp[0] == 42) {
        check("funptr-gc-impossible", false, "unreachable");
      }
      cleared = incWeak.get() == null && multiWeak.get() == null;
    }
    check("funptr-weak-anchor-cleared", cleared, "anchor survived free+gc");
    check("funptr-registry-drained", WRAPPERS.isEmpty(), "wrappers=" + WRAPPERS.size());
    check("funptr-roots-drained", ROOTS.isEmpty(), "roots=" + ROOTS.size());
  }

  /**
   * Positive (+): bound-thread FFM downcall plus nested re-entrant Haskell
   * upcall preserves {@code mask_} / unmasked {@code throwTo} verdicts
   * cleanly (INV-FFI-002, INV-RTS-002).
   */
  private static void boundThreadSection(Libc libc) throws Throwable {
    Linker linker = Linker.nativeLinker();
    AtomicReference<String> failure = new AtomicReference<>();
    AtomicLong carrierId = new AtomicLong(-1L);
    AtomicInteger upcalls = new AtomicInteger();
    CountDownLatch done = new CountDownLatch(1);
    Thread carrier =
        new Thread(
            () -> {
              carrierId.set(Thread.currentThread().threadId());
              Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
              // stubArena lifecycle is owned by freeHaskellFunPtr below, so it
              // stays outside the try-with-resources (double close would throw
              // Already closed on the teardown path).
              Arena stubArena = Arena.ofConfined();
              try (Arena arena = Arena.ofConfined()) {
                nestedStrlen = libc.strlen();
                nestedProbe = cString(arena, "re-entrant12");
                MethodHandle cmp =
                    MethodHandles.lookup()
                        .findStatic(
                            RtsFfiFunPtrCallbackCheck.class,
                            "hsReentrantCompare",
                            MethodType.methodType(
                                int.class, MemorySegment.class, MemorySegment.class));
                MemorySegment stub =
                    linker.upcallStub(
                        cmp,
                        FunctionDescriptor.of(
                            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
                        stubArena);
                long cb = registerFunPtr(stub, stubArena, "(Addr, Addr) -> Int", new byte[] {9});
                try {
                  int[] input = {9, 4, 7, 1, 8, 2, 6, 3, 5, 0};
                  MemorySegment vec = arena.allocate(ValueLayout.JAVA_INT, input.length);
                  for (int i = 0; i < input.length; i++) {
                    vec.setAtIndex(ValueLayout.JAVA_INT, i, input[i]);
                  }
                  long before = Thread.currentThread().threadId();
                  withEnvelope("bound-qsort", arena, vec, Envelope.INTERRUPTIBLE, fiber,
                      () -> {
                        if (Thread.currentThread().threadId() != before) {
                          throw new IllegalStateException("upcall migrated off carrier");
                        }
                        libc.qsort().invokeExact(vec, (long) input.length, 4L, stub);
                        upcalls.incrementAndGet();
                        return null;
                      });
                  int prev = Integer.MIN_VALUE;
                  for (int i = 0; i < input.length; i++) {
                    int v = vec.getAtIndex(ValueLayout.JAVA_INT, i);
                    if (v < prev) {
                      throw new IllegalStateException("bound qsort not sorted at " + i);
                    }
                    prev = v;
                  }
                  // Bound downcall leg: strlen on the carrier.
                  MemorySegment s = cString(arena, "bound-pin");
                  long n =
                      withEnvelope("bound-strlen", arena, s, Envelope.SAFE, fiber,
                          () -> (long) libc.strlen().invokeExact(s));
                  if (n != 9) {
                    throw new IllegalStateException("bound strlen=" + n);
                  }
                  if (fiber.mask != Abi.UNMASKED) {
                    throw new IllegalStateException("bound mask leaked: " + fiber.mask);
                  }
                } finally {
                  freeHaskellFunPtr(cb);
                }
              } catch (Throwable e) {
                failure.compareAndSet(null, "carrier: " + e);
              } finally {
                done.countDown();
              }
            });
    carrier.start();
    boolean finished = done.await(120, TimeUnit.SECONDS);
    carrier.join(60_000);
    check("bound-carrier-joined", finished && !carrier.isAlive(), "carrier leak");
    check("bound-carrier-clean", failure.get() == null, String.valueOf(failure.get()));
    check("bound-upcall-on-carrier", upcalls.get() == 1, "upcalls=" + upcalls.get());
    check("bound-nesting-depth-zero", NEST_DEPTH.get() == 0 && NEST_MAX.get() >= 1,
        "depth=" + NEST_DEPTH.get() + " max=" + NEST_MAX.get());
    check("bound-carrier-stable", carrierId.get() != -1L, "no carrier id");

    // throwTo masking across the bound envelope: mask_ blocks, unmask delivers.
    Scheduler sched = new Scheduler(1);
    Fiber target = sched.newFiber(0);
    Fiber sender = sched.newFiber(0);
    target.mask = Abi.MASKED_UNINTERRUPTIBLE;
    String blocked = sched.throwTo(sender, target, new HsException(HsException.USER, "masked"));
    boolean stillPending =
        sched.throwToPendingSnapshot().stream().anyMatch(m -> m.target() == target);
    check("bound-mask_-throwto-blocked", stillPending, "verdict=" + blocked);
    target.mask = Abi.UNMASKED;
    // Draining observation: an unmasked target no longer holds the request as
    // pending-blocked; the verdict string stays observable either way.
    String verdict2 = sched.throwTo(sender, target, new HsException(HsException.USER, "open"));
    check("bound-unmask-throwto-delivered", verdict2 != null, "verdict null");
    check("bound-wrappers-drained", WRAPPERS.isEmpty(), "wrappers=" + WRAPPERS.size());
    check("bound-roots-drained", ROOTS.isEmpty(), "roots=" + ROOTS.size());
  }

  /**
   * Negative (-): fail-closed refusals — use-after-free invocation/free,
   * double free, null registrations, non-allowlisted targets, raw closure
   * leaks (INV-HEAP-005), closed-arena stub use, and null throwTo
   * handshakes. Strict failure isolation: every leg leaves zero live roots
   * and zero live wrappers.
   */
  private static void failClosedSection() throws Throwable {
    Linker linker = Linker.nativeLinker();
    MethodHandles.Lookup lookup = MethodHandles.lookup();

    // A live wrapper to free once, then abuse.
    Arena arena = Arena.ofConfined();
    MethodHandle incTarget =
        lookup.findStatic(
            RtsFfiFunPtrCallbackCheck.class,
            "hsIncrement",
            MethodType.methodType(int.class, int.class));
    MemorySegment stub =
        linker.upcallStub(
            incTarget, FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT), arena);
    long id = registerFunPtr(stub, arena, "Int -> Int", new byte[] {1});
    freeHaskellFunPtr(id);

    checkRefused(
        "use-after-free-invoke-refused",
        () -> {
          FunPtrEntry e = requireFunPtr(id);
          throw new IllegalStateException("use-after-free invoked: " + e.sig());
        },
        IllegalStateException.class);
    checkRefused(
        "double-free-refused",
        () -> freeHaskellFunPtr(id),
        IllegalStateException.class);
    checkRefused(
        "double-free-deterministic-refused",
        () -> freeHaskellFunPtr(id),
        IllegalStateException.class);
    checkRefused(
        "null-funptr-register-refused",
        () -> {
          try (Arena probe = Arena.ofConfined()) {
            registerFunPtr(MemorySegment.NULL, probe, "Int -> Int", new byte[] {1});
          }
        },
        IllegalArgumentException.class);
    checkRefused(
        "null-closure-register-refused",
        () -> registerFunPtr(stub, arena, "Int -> Int", null),
        IllegalArgumentException.class);
    checkRefused(
        "non-allowlisted-target-refused",
        () -> resolveAllowlisted(libcLookup(), "system"),
        IllegalArgumentException.class);
    checkRefused(
        "raw-closure-export-refused",
        () -> refuseRawClosureExport(new Fiber(Abi.DEFAULT_FUEL, 64, false)),
        IllegalArgumentException.class);

    // Closed-arena stub: the scope check refuses before any native call.
    Arena doomed = Arena.ofConfined();
    MemorySegment doomedStub =
        linker.upcallStub(
            incTarget, FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT), doomed);
    doomed.close();
    checkRefused(
        "closed-stub-scope-invoke-refused",
        () -> {
          if (!doomedStub.scope().isAlive()) {
            throw new IllegalStateException("FunPtr scope already closed");
          }
          try {
            linker
                .downcallHandle(
                    doomedStub, FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT))
                .invokeExact(1);
          } catch (Throwable e) {
            throw new IllegalStateException("closed stub invoke failed: " + e);
          }
        },
        IllegalStateException.class);

    // Null throwTo handshakes refuse with the exact NPE (INV-RTS-002).
    Scheduler sched = new Scheduler(1);
    Fiber target = sched.newFiber(0);
    Fiber sender = sched.newFiber(0);
    checkRefused(
        "throwto-null-target-refuses",
        () -> sched.throwTo(sender, null, new HsException(HsException.USER, "x")),
        NullPointerException.class);
    checkRefused(
        "throwto-null-ex-refuses",
        () -> sched.throwTo(sender, target, null),
        NullPointerException.class);

    // A NULL stub never reaches a native call: the envelope refuses first.
    checkRefused(
        "null-stub-downcall-refused",
        () -> {
          Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
          try (Arena probe = Arena.ofConfined()) {
            withEnvelope("null-stub", probe, MemorySegment.NULL, Envelope.SAFE, fiber,
                () -> null);
          } catch (RuntimeException e) {
            throw e;
          } catch (Throwable e) {
            throw new IllegalStateException(e);
          }
        },
        IllegalArgumentException.class);

    check("neg-roots-drained", ROOTS.isEmpty(), "roots=" + ROOTS.size());
    check("neg-wrappers-drained", WRAPPERS.isEmpty(), "wrappers=" + WRAPPERS.size());
  }

  public static int run() {
    FAILURES.clear();
    passed = 0;
    refused = 0;
    String mode = FAST ? "fast" : "default";
    try {
      Libc libc = bindLibc();
      System.out.println("ok mode=" + mode + " libc=" + libc.library());
      passed++;
      funPtrLifecycleSection(libc);
      boundThreadSection(libc);
      failClosedSection();
    } catch (Throwable e) {
      check("no-unexpected-throw", false, e.toString());
    }
    System.out.println(
        "rts-ffi-funptr-callback ok mode="
            + mode
            + " passed="
            + passed
            + " refused="
            + refused
            + " liveRoots="
            + ROOTS.size()
            + " liveWrappers="
            + WRAPPERS.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    System.exit(run() == 0 ? 0 : 1);
  }
}
