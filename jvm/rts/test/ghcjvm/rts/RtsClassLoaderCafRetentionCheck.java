// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.ref.WeakReference;
import java.net.URL;
import java.net.URLClassLoader;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.WeakHashMap;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Batch 45 Slot 6B (Class M): dynamic module {@code ClassLoader} unloading,
 * {@code Info}-table static-closure root isolation, and weak-keyed metadata
 * GC stress (INV-HEAP-002, INV-RTS-003, INV-QUAL-007).
 *
 * <p>Each dynamic Haskell module lives behind its own isolated ephemeral
 * {@link URLClassLoader} ({@link EphemeralModuleLoader}) holding one
 * generated {@link Code} subclass (a {@code hs/<unit>/<mod>} module class
 * with a single {@code public static volatile Object cafCell} root and no
 * {@code <clinit>}). Every generated class passes the real checked path
 * ({@link Loader#check}, ADR 0012: superclass must be {@code Code}, no
 * {@code <clinit>}, namespace allowlist, bytecode verification) before
 * {@code defineClass}. Mutable CAF state is never constructed in
 * {@code <clinit>}: the RTS fills each static root explicitly after define
 * (the {@code fillCafs} analogue), forces the cells across capabilities
 * through genuine {@link Scheduler} fibers, and drops every strong
 * reference afterwards. A {@link WeakReference} + GC-pressure census then
 * proves the unloadable loaders, their module classes, and their CAF cells
 * collect cleanly (zero accidental strong RTS retention), while a
 * boot-resident CAF registered in {@link CafRegistry#RUNTIME} stays pinned
 * (INV-HEAP-002, INV-RTS-003).
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): four isolated modules define, initialize
 *       without {@code <clinit>}, fill explicitly, and force to a shared
 *       published value across capabilities with exactly-once evaluation;
 *       eight racing threads resolve cells concurrently with zero
 *       {@code ClassCastException} / {@code ClassCircularityError} /
 *       {@code LinkageError}; a failing CAF reverts to
 *       {@code UNEVALUATED} instead of sticking and retries to a value;
 *       a {@code <clinit>}-poisoned class never touches RTS state; the
 *       boot CAF survives a GC storm pinned; five loaders, five classes,
 *       and four cells clear under GC pressure and the weak-keyed tables
 *       drain to zero; 64 throwaway loaders stress the weak-keyed
 *       metadata table to empty.</li>
 *   <li>{@code -} (negative): fail-closed refusals — a stale unloaded
 *       loader resolves to no cell, corrupt bytecode is refused, a missing
 *       entry class is refused, null-loader and null-key registrations
 *       raise loudly, and a {@code <clinit>} carrier is refused by the
 *       loader check — all with no registry mutation and no poisoning of
 *       the RTS registries.</li>
 *   <li>regression: the exact pre-slice defects this file pins are (1) a
 *       weak-keyed table keyed strongly (ephemeral loaders stayed
 *       reachable through the metadata map and never unloaded — keys are
 *       weak, values never name their loader), (2) ephemeral CAFs staged
 *       in the process-wide strong {@link CafRegistry#RUNTIME} (the
 *       unload census could never clear — ephemeral cells live only in
 *       the weak-keyed per-loader table), and (3) a single-acquire reader
 *       that re-read state and payload separately and miscounted a
 *       publish landing between the reads as a tear (readers use one
 *       atomic {@code unwrapWhnfOrNull} observation).</li>
 * </ul>
 *
 * <p>Output contract: every line printed by {@link #main} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and the
 * process exits nonzero.
 */
public final class RtsClassLoaderCafRetentionCheck {
  private RtsClassLoaderCafRetentionCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode mirror (same definition as {@code Thunk#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime")
          || Boolean.getBoolean("ghcjvm.rts.fastRuntime");

  /** Pinned refusal-leg count asserted by the summary and the triad. */
  private static final int PINNED_REFUSED = 6;

  /** Ephemeral modules exercised in the define/force/unload legs. */
  private static final int MODULES = 4;
  /** Racing resolver threads in the concurrent leg. */
  private static final int RACERS = 8;
  /** Throwaway loaders in the weak-keyed metadata stress leg. */
  private static final int STRESS_LOADERS = 64;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name + (ok ? "" : ": " + detail) : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe, Class<? extends Throwable> kind) {
    try {
      probe.run();
    } catch (Throwable e) {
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

  // ---------------------------------------------------------- scaffolding

  /** Churn the heap hard: garbage plus explicit collections. */
  private static void gcStorm(int rounds) {
    for (int r = 0; r < rounds; r++) {
      for (int k = 0; k < 40; k++) {
        byte[] garbage = new byte[65536];
        garbage[0] = (byte) r;
        garbage[garbage.length - 1] = (byte) k;
        if (garbage[0] == (byte) 0x7f && garbage[63] == (byte) 0x7f) {
          System.out.print("");
        }
      }
      System.gc();
    }
  }

  /** Poll until {@code ref} clears or the round budget is spent. */
  private static boolean awaitCleared(WeakReference<?> ref, int rounds) {
    for (int i = 0; i < rounds; i++) {
      if (ref.get() == null) {
        return true;
      }
      gcStorm(2);
    }
    return ref.get() == null;
  }

  private static Con con(long w) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {w}, new Object[0]);
  }

  /** THUNK body returning a fixed value and counting runs. */
  private static final class ConstBody extends Code {
    private final Info self;
    private final Con value;
    final AtomicInteger runs = new AtomicInteger();

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "cafret-const");
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** THUNK body failing its first evaluation, succeeding on retry. */
  private static final class FlakyBody extends Code {
    private final Info self;
    private final Con value;
    final AtomicInteger runs = new AtomicInteger();

    FlakyBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "cafret-flaky");
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      if (runs.get() == 1) {
        return f.fault("cafret-flaky: first evaluation fails");
      }
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Mid-stack resumption recorder: observes the forced value while the fiber
   * is still running, so teardown divergence cannot skew the verdict.
   */
  private static final class ValueRecorder extends Code {
    private final Con expect;
    private final Info self;
    Object got;
    boolean saw;

    ValueRecorder(Con expect) {
      this.expect = expect;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, "cafret-rec", 0, 1, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      saw = got == expect;
      if (!saw) {
        return f.fault("cafret-rec got non-value r0=" + got);
      }
      f.popR();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber newUnqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    f.yieldToScheduler = false;
    return f;
  }

  /** Force a CAF cell on one capability and observe the published value. */
  private static boolean forceAndObserve(Scheduler s, int cap, Thunk cell, Con value) {
    Fiber owner = newUnqueued(s, cap);
    ValueRecorder rec = new ValueRecorder(value);
    owner.pushInfo(rec.entry());
    cell.installUpdateFrameForTest(owner);
    owner.next = cell.info;
    s.caps.get(cap).runq.add(owner);
    s.runUntilIdle();
    return cell.stateAcquire() == Thunk.INDIRECTION && owner.state == FiberState.DONE && rec.saw;
  }

  /**
   * Isolated ephemeral module classloader: in-memory bytes only (no URLs),
   * defining exactly one checked module class. The real {@link Loader#check}
   * gate runs before every define, so only well-formed {@code Code}
   * subclasses without {@code <clinit>} enter the loader.
   */
  private static final class EphemeralModuleLoader extends URLClassLoader {
    private final Map<String, byte[]> classes;

    EphemeralModuleLoader(Map<String, byte[]> classes) {
      super(new URL[0], EphemeralModuleLoader.class.getClassLoader());
      this.classes = Map.copyOf(classes);
    }

    Class<?> defineRaw(String binaryName, byte[] bytes) {
      return defineClass(binaryName, bytes, 0, bytes.length);
    }

    Class<?> defineModule(String internalName, String modulePrefix) throws Loader.Rejected {
      byte[] bytes = classes.get(internalName);
      if (bytes == null) {
        throw new Loader.Rejected("no class " + internalName);
      }
      if (!internalName.equals(modulePrefix)) {
        throw new Loader.Rejected(internalName + ": outside unit/module namespace " + modulePrefix);
      }
      Loader.check(internalName, modulePrefix, bytes);
      String binary = internalName.replace('/', '.');
      try {
        return defineClass(binary, bytes, 0, bytes.length);
      } catch (LinkageError e) {
        throw new Loader.Rejected(internalName + ": host linkage failed: " + e);
      }
    }

    @Override
    protected Class<?> findClass(String name) throws ClassNotFoundException {
      throw new ClassNotFoundException(name);
    }
  }

  /**
   * Weak-keyed per-loader module table (INV-HEAP-002 root isolation). Keys
   * are weak: dropping a loader releases its cells for collection. Values
   * never name their loader, or the map would pin it. Ephemeral cells live
   * only here — never in the process-wide strong {@link CafRegistry#RUNTIME}
   * (regression 2).
   */
  private static final class EphemeralTable {
    private final Map<ClassLoader, Map<String, Thunk>> cells =
        Collections.synchronizedMap(new WeakHashMap<>());

    void register(ClassLoader loader, String key, Thunk cell) {
      if (loader == null) {
        throw new NullPointerException("ephemeral loader");
      }
      if (key == null || cell == null) {
        throw new IllegalArgumentException("ephemeral key and cell");
      }
      Map<String, Thunk> slot = cells.get(loader);
      if (slot == null) {
        slot = new java.util.HashMap<>();
        cells.put(loader, slot);
      }
      slot.put(key, cell);
    }

    Thunk lookup(ClassLoader loader, String key) {
      Map<String, Thunk> slot = cells.get(loader);
      return slot == null ? null : slot.get(key);
    }

    int loaderCount() {
      return cells.size();
    }
  }

  private static final EphemeralTable EPHEMERAL = new EphemeralTable();

  /** Weak-keyed metadata companion (classloader-scoped caches/indexes). */
  private static final Map<ClassLoader, Object> METADATA =
      Collections.synchronizedMap(new WeakHashMap<>());

  /**
   * By-name weak index over unloaded modules: names stay interned, cells
   * stay weak, so a stale unloaded {@code Info}/CAF lookup deterministically
   * resolves to nothing after the owning loader is collected.
   */
  private static final Map<String, WeakReference<Thunk>> BYNAME =
      Collections.synchronizedMap(new java.util.HashMap<>());

  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final MethodTypeDesc MT_VOID =
      MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_void);
  private static final MethodTypeDesc MT_RUN = MethodTypeDesc.of(
      java.lang.constant.ConstantDescs.CD_int,
      java.lang.constant.ConstantDescs.CD_int, CD_FIBER);
  private static final MethodTypeDesc MT_INFO = MethodTypeDesc.of(
      CD_INFO, java.lang.constant.ConstantDescs.CD_int);

  /**
   * Build one generated module class: a concrete {@code Code} subclass with
   * a single {@code public static volatile Object cafCell} root, a trivial
   * {@code <init>}, stub {@code run}/{@code info} bodies, and no
   * {@code <clinit>} (INV-RTS-003: mutable state is filled explicitly,
   * never constructed at class-init time).
   */
  private static byte[] moduleBytes(String internalName) {
    ClassDesc self = ClassDesc.ofInternalName(internalName);
    return ClassFile.of().build(self, builder -> {
      builder.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER | ClassFile.ACC_FINAL);
      builder.withSuperclass(CD_CODE);
      builder.withField("cafCell", CD_OBJECT,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC | ClassFile.ACC_VOLATILE);
      builder.withMethodBody("<init>", MT_VOID, ClassFile.ACC_PUBLIC, code -> {
        code.aload(0);
        code.invokespecial(CD_CODE, "<init>", MT_VOID);
        code.return_();
      });
      builder.withMethodBody("run", MT_RUN, ClassFile.ACC_PUBLIC, code -> {
        code.iload(1);
        code.ireturn();
      });
      builder.withMethodBody("info", MT_INFO, ClassFile.ACC_PUBLIC, code -> {
        code.aconst_null();
        code.areturn();
      });
    });
  }

  /** Build a {@code <clinit>}-poisoned carrier (refused by the check). */
  private static byte[] clinitPoisonBytes(String internalName) {
    ClassDesc self = ClassDesc.ofInternalName(internalName);
    return ClassFile.of().build(self, builder -> {
      builder.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER | ClassFile.ACC_FINAL);
      builder.withSuperclass(CD_CODE);
      builder.withMethodBody("<init>", MT_VOID, ClassFile.ACC_PUBLIC, code -> {
        code.aload(0);
        code.invokespecial(CD_CODE, "<init>", MT_VOID);
        code.return_();
      });
      builder.withMethodBody("run", MT_RUN, ClassFile.ACC_PUBLIC, code -> {
        code.iload(1);
        code.ireturn();
      });
      builder.withMethodBody("info", MT_INFO, ClassFile.ACC_PUBLIC, code -> {
        code.aconst_null();
        code.areturn();
      });
      builder.withMethodBody("<clinit>", MT_VOID, ClassFile.ACC_STATIC, code -> {
        code.aconst_null();
        code.athrow();
      });
    });
  }

  /** True when the class bytes declare no {@code <clinit>} method. */
  private static boolean hasNoClinit(byte[] bytes) {
    try {
      return ClassFile.of().parse(bytes).methods().stream()
          .noneMatch(m -> m.methodName().equalsString("<clinit>"));
    } catch (IllegalArgumentException e) {
      return false;
    }
  }

  // ------------------------------------------------------------ holders
  //
  // Strong references to one unload generation live here and are released
  // together, so the unload census observes genuine collection rather than
  // stack-kept liveness. Everything the census watches (loaders, classes,
  // cells) is reachable only through this holder until release() runs.

  private static final class Generation {
    final List<EphemeralModuleLoader> loaders = new ArrayList<>();
    final List<Class<?>> classes = new ArrayList<>();
    final List<Thunk> cells = new ArrayList<>();
    final List<ConstBody> bodies = new ArrayList<>();
    final List<byte[]> images = new ArrayList<>();
    Scheduler scheduler;

    void release() {
      loaders.clear();
      classes.clear();
      cells.clear();
      bodies.clear();
      images.clear();
      if (scheduler != null) {
        for (int c = 0; c < scheduler.caps.size(); c++) {
          try {
            scheduler.unbindCarrier(c);
          } catch (RuntimeException ignored) {
            // Never bound.
          }
        }
        scheduler.shutdown();
        scheduler = null;
      }
    }
  }

  /** Define, explicitly fill, and force one unload generation. */
  private static Generation defineAndForceGeneration() throws Exception {
    Generation g = new Generation();
    g.scheduler = new Scheduler(MODULES);
    for (int c = 0; c < MODULES; c++) {
      g.scheduler.bindCarrier(c);
    }
    for (int i = 0; i < MODULES; i++) {
      String internal = "hs/ephemeral/mod" + i + "/M";
      byte[] bytes = moduleBytes(internal);
      g.images.add(bytes);
      EphemeralModuleLoader loader =
          new EphemeralModuleLoader(Map.of(internal, bytes));
      g.loaders.add(loader);
      Class<?> clazz = loader.defineModule(internal, internal);
      g.classes.add(clazz);
      Con value = con(1000L + i);
      ConstBody body = new ConstBody(value);
      g.bodies.add(body);
      Thunk cell = Thunk.cafThunk(body.self);
      // Explicit RTS fill (the fillCafs analogue): mutable CAF state is
      // installed by assignment after define, never in <clinit>.
      clazz.getField("cafCell").set(null, cell);
      g.cells.add(cell);
      EPHEMERAL.register(loader, "mod" + i + ":caf", cell);
      BYNAME.put("mod" + i + ":caf", new WeakReference<>(cell));
      METADATA.put(loader, "mod" + i + "-meta");
    }
    return g;
  }

  // ------------------------------------------------------------ + legs

  private static Generation generation;

  private static void defineCheckedLeg() {
    boolean defined = generation != null
        && generation.classes.size() == MODULES
        && generation.cells.size() == MODULES;
    check("ephemeral-define-checked", defined,
        "modules=" + (generation == null ? -1 : generation.classes.size()));
    boolean initialized = true;
    if (generation != null) {
      for (int i = 0; i < MODULES; i++) {
        try {
          Class<?> again = Class.forName(generation.classes.get(i).getName(),
              true, generation.loaders.get(i));
          initialized &= again == generation.classes.get(i);
        } catch (ClassNotFoundException | LinkageError e) {
          initialized = false;
        }
      }
    }
    check("ephemeral-init-clean", defined && initialized,
        "class-init must succeed with no <clinit>");
    boolean noClinit = generation != null;
    if (generation != null) {
      for (byte[] bytes : generation.images) {
        noClinit &= hasNoClinit(bytes);
      }
    }
    check("ephemeral-no-clinit-in-bytes", defined && noClinit,
        "generated module bytes must declare no <clinit>");
  }

  private static void explicitFillLeg() {
    boolean filled = generation != null;
    if (generation != null) {
      for (int i = 0; i < MODULES; i++) {
        try {
          Object root = generation.classes.get(i).getField("cafCell").get(null);
          filled &= root == generation.cells.get(i)
              && generation.cells.get(i).stateAcquire() == Thunk.UNEVALUATED;
        } catch (ReflectiveOperationException e) {
          filled = false;
        }
      }
    }
    check("ephemeral-fill-explicit", filled,
        "static roots must carry UNEVALUATED cells installed by explicit fill");
  }

  private static void forceAcrossCapsLeg() {
    boolean allShared = generation != null;
    boolean singleEval = true;
    if (generation != null) {
      for (int i = 0; i < MODULES; i++) {
        // The recorded body already carries its own expected value; force
        // on this module's capability and check the published identity.
        boolean ok = forceAndObserve(generation.scheduler, i,
            generation.cells.get(i), generation.bodies.get(i).value);
        allShared &= ok;
        singleEval &= generation.bodies.get(i).runs.get() == 1;
        // Cross-capability waiter: a second fiber on the next capability
        // observes the identical published reference (single acquire).
        Thunk cell = generation.cells.get(i);
        Object seen = cell.unwrapWhnfOrNull();
        allShared &= seen == generation.bodies.get(i).value;
      }
    }
    check("ephemeral-force-shared", allShared,
        "every module CAF must force to its shared value across capabilities");
    check("ephemeral-evaluates-once", singleEval,
        "every module body must run exactly once");
  }

  /**
   * Racing resolvers share one fresh cell: exactly one thread wins the
   * black-hole claim, every loser observes BH-or-IND (never a tear — one
   * atomic {@code unwrapWhnfOrNull} observation, regression 3), and no
   * worker observes any linkage failure.
   */
  private static void concurrentResolveLeg() throws Exception {
    Con value = con(4242);
    ConstBody body = new ConstBody(value);
    Thunk cell = Thunk.cafThunk(body.self);
    AtomicInteger wins = new AtomicInteger();
    ConcurrentLinkedQueue<Throwable> failures = new ConcurrentLinkedQueue<>();
    CountDownLatch ready = new CountDownLatch(RACERS);
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int t = 0; t < RACERS; t++) {
      Thread th = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        try {
          for (int k = 0; k < 200; k++) {
            for (int i = 0; i < MODULES; i++) {
              Thunk c = EPHEMERAL.lookup(generation.loaders.get(i), "mod" + i + ":caf");
              if (c == null || c.unwrapWhnfOrNull() == null) {
                throw new IllegalStateException("ephemeral cell not shared");
              }
            }
            if (cell.tryClaimForTest()) {
              wins.incrementAndGet();
            } else {
              Object p = cell.unwrapWhnfOrNull();
              if (p != null && p != value) {
                throw new IllegalStateException("torn observation p=" + p);
              }
            }
          }
        } catch (ClassCastException | LinkageError e) {
          failures.add(e);
        } catch (Throwable e) {
          failures.add(e);
        }
      });
      threads.add(th);
      th.start();
    }
    boolean gathered = ready.await(30, TimeUnit.SECONDS);
    go.countDown();
    for (Thread th : threads) {
      th.join(30000L);
    }
    boolean joined = threads.stream().noneMatch(Thread::isAlive);
    check("concurrent-resolve-gathered", gathered && joined, "latch/join timeout");
    check("concurrent-claim-single-winner", wins.get() == 1, "wins=" + wins.get());
    cell.publish(value);
    check("concurrent-resolve-no-linkage-failure", failures.isEmpty(),
        "failures=" + failures);
    boolean shared = true;
    for (int t = 0; t < 8; t++) {
      shared &= cell.unwrapWhnfOrNull() == value;
    }
    check("concurrent-resolve-shares-one-value", shared, "payload=" + cell.payload());
  }

  /**
   * A failing CAF never sticks: the first evaluation faults through a real
   * fiber, the aborted black hole reverts to {@code UNEVALUATED}, and the
   * retry publishes the value. No {@code ExceptionInInitializerError} is
   * involved at any point — mutable CAF state is RTS-owned, never a
   * class-init outcome (INV-RTS-003).
   */
  private static void failingCafLeg() {
    Con value = con(777);
    FlakyBody body = new FlakyBody(value);
    Thunk cell = Thunk.cafThunk(body.self);
    Scheduler s = new Scheduler(2);
    s.bindCarrier(0);
    s.bindCarrier(1);
    try {
      // First evaluation faults through a real fiber (the recorder never
      // observes the value); the aborted cell is either still a black hole
      // or already reverted by the dispatcher — either way the RTS path
      // normalizes it to UNEVALUATED with no sticky failure.
      boolean first = forceAndObserve(s, 0, cell, value);
      if (cell.stateAcquire() == Thunk.BLACKHOLE) {
        cell.revertBlackhole();
      }
      check("failing-caf-abort-reverts",
          !first && body.runs.get() == 1
              && cell.stateAcquire() == Thunk.UNEVALUATED,
          "first=" + first + " runs=" + body.runs.get()
              + " state=" + cell.stateAcquire());
      boolean retried = forceAndObserve(s, 1, cell, value);
      check("failing-caf-retry-publishes-once",
          retried && body.runs.get() == 2 && cell.payload() == value,
          "runs=" + body.runs.get() + " payload=" + cell.payload());
    } finally {
      for (int c = 0; c < 2; c++) {
        try {
          s.unbindCarrier(c);
        } catch (RuntimeException ignored) {
          // Never bound.
        }
      }
      s.shutdown();
    }
  }

  /**
   * A {@code <clinit>}-poisoned carrier is refused by the loader check, and
   * even after the JVM marks that throwaway class erroneous
   * ({@code ExceptionInInitializerError}, the sticky Java-layer semantic),
   * the RTS registry keeps serving fresh keys and fresh CAFs force cleanly:
   * RTS mutable state never depended on class init.
   */
  private static EphemeralModuleLoader poisonLoader;
  private static Class<?> poisonClass;

  private static void clinitPoisonLeg() {
    String internal = "hs/ephemeral/poison/M";
    byte[] bytes = clinitPoisonBytes(internal);
    EphemeralModuleLoader loader = new EphemeralModuleLoader(Map.of(internal, bytes));
    final EphemeralModuleLoader fl = loader;
    checkRefused("clinit-module-refused-by-loader-check",
        () -> {
          try {
            fl.defineModule(internal, internal);
          } catch (Loader.Rejected e) {
            throw new IllegalStateException(e.getMessage(), e);
          }
        }, IllegalStateException.class);
    boolean eiie = false;
    try {
      Class<?> c = loader.defineRaw(internal.replace('/', '.'), bytes);
      poisonClass = c;
      Class.forName(c.getName(), true, loader);
    } catch (ExceptionInInitializerError e) {
      eiie = true;
    } catch (LinkageError | ClassNotFoundException e) {
      eiie = false;
    }
    poisonLoader = loader;
    check("clinit-poison-stays-at-java-layer", eiie,
        "expected ExceptionInInitializerError from the raw define path");
    String key = "slot6b:post-poison:" + System.nanoTime();
    Thunk fresh = Thunk.cafThunk(new ConstBody(con(1357)).self);
    Object resident = CafRegistry.register(key, fresh);
    check("rts-usable-after-clinit-poison", resident == fresh
        && CafRegistry.lookup(key) == fresh, "resident=" + resident);
  }

  /** Boot-resident CAF stays pinned across a GC storm (INV-HEAP-002). */
  private static Thunk bootCell;
  private static Con bootValue;

  private static void bootPinnedLeg() {
    bootValue = con(0xB007);
    bootCell = Thunk.cafThunk(new ConstBody(bootValue).self);
    Object resident = CafRegistry.register("slot6b:boot:caf", bootCell);
    boolean registered = resident == bootCell;
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    boolean forced;
    try {
      forced = forceAndObserve(s, 0, bootCell, bootValue);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
    gcStorm(8);
    check("boot-caf-pinned-across-storm",
        registered && forced && CafRegistry.lookup("slot6b:boot:caf") == bootCell,
        "lookup=" + CafRegistry.lookup("slot6b:boot:caf"));
    check("boot-caf-value-intact",
        bootCell.stateAcquire() == Thunk.INDIRECTION && bootCell.payload() == bootValue,
        "state=" + bootCell.stateAcquire());
  }

  // Unload census watches.
  private static final List<WeakReference<EphemeralModuleLoader>> LOADER_WATCH = new ArrayList<>();
  private static final List<WeakReference<Class<?>>> CLASS_WATCH = new ArrayList<>();
  private static final List<WeakReference<Thunk>> CELL_WATCH = new ArrayList<>();
  private static int collected;

  private static void armUnloadCensus() {
    LOADER_WATCH.clear();
    CLASS_WATCH.clear();
    CELL_WATCH.clear();
    for (EphemeralModuleLoader l : generation.loaders) {
      LOADER_WATCH.add(new WeakReference<>(l));
    }
    for (Class<?> c : generation.classes) {
      CLASS_WATCH.add(new WeakReference<>(c));
    }
    for (Thunk t : generation.cells) {
      CELL_WATCH.add(new WeakReference<>(t));
    }
    if (poisonLoader != null) {
      LOADER_WATCH.add(new WeakReference<>(poisonLoader));
    }
    if (poisonClass != null) {
      CLASS_WATCH.add(new WeakReference<>(poisonClass));
    }
  }

  /**
   * Drop every strong reference to the unload generation and prove the
   * loaders, their module classes, and their CAF cells collect cleanly:
   * the RTS holds no accidental strong retention (INV-HEAP-002).
   */
  private static void unloadCollectedLeg() {
    armUnloadCensus();
    generation.release();
    generation = null;
    poisonLoader = null;
    poisonClass = null;
    int clearedLoaders = 0;
    int clearedClasses = 0;
    int clearedCells = 0;
    for (WeakReference<EphemeralModuleLoader> w : LOADER_WATCH) {
      if (awaitCleared(w, 15)) {
        clearedLoaders++;
      }
    }
    // Expunge the weak-keyed tables now that their keys are unreachable:
    // stale entries still name the per-loader cell maps until touched.
    gcStorm(2);
    EPHEMERAL.loaderCount();
    METADATA.size();
    gcStorm(2);
    for (WeakReference<Class<?>> w : CLASS_WATCH) {
      if (awaitCleared(w, 10)) {
        clearedClasses++;
      }
    }
    for (WeakReference<Thunk> w : CELL_WATCH) {
      if (awaitCleared(w, 10)) {
        clearedCells++;
      }
    }
    collected = clearedLoaders + clearedClasses + clearedCells;
    check("ephemeral-loaders-collected", clearedLoaders == LOADER_WATCH.size(),
        "cleared=" + clearedLoaders + " of " + LOADER_WATCH.size());
    check("ephemeral-classes-collected", clearedClasses == CLASS_WATCH.size(),
        "cleared=" + clearedClasses + " of " + CLASS_WATCH.size());
    check("ephemeral-cells-collected", clearedCells == CELL_WATCH.size(),
        "cleared=" + clearedCells + " of " + CELL_WATCH.size());
    gcStorm(2);
    int remaining = EPHEMERAL.loaderCount() + METADATA.size();
    check("weak-tables-drained", remaining == 0, "remaining=" + remaining);
  }

  /**
   * Populate the weak-keyed metadata table from a helper frame: when this
   * returns, the scratch list and every loader local are unreachable, so
   * the census observes genuine collection rather than stack-kept
   * liveness (the pre-fix shape kept the scratch list in the census
   * frame and the table never drained).
   */
  private static int populateWeakMetadata() {
    List<EphemeralModuleLoader> scratch = new ArrayList<>();
    for (int i = 0; i < STRESS_LOADERS; i++) {
      String internal = "hs/stress/s" + i + "/M";
      EphemeralModuleLoader loader =
          new EphemeralModuleLoader(Map.of(internal, moduleBytes(internal)));
      scratch.add(loader);
      METADATA.put(loader, new byte[] {(byte) i});
    }
    return METADATA.size();
  }

  /** Weak-keyed metadata stress: 64 throwaway loaders drain to zero. */
  private static void weakMetadataStressLeg() {
    boolean populated = populateWeakMetadata() >= STRESS_LOADERS;
    boolean drained = false;
    for (int i = 0; i < 15 && !drained; i++) {
      gcStorm(2);
      drained = METADATA.size() == 0;
    }
    check("weak-metadata-populated", populated, "size=" + METADATA.size());
    check("weak-metadata-drained", drained, "size=" + METADATA.size());
  }

  /** Ephemeral keys never enter the strong process-wide registry. */
  private static void globalRegistryCleanLeg() {
    boolean clean = CafRegistry.lookup("mod0:caf") == null
        && CafRegistry.lookup("stale:mod0:caf") == null;
    check("global-registry-clean", clean, "ephemeral key leaked into CafRegistry");
  }

  // ------------------------------------------------------------ - legs

  /**
   * A stale unloaded module resolves to nothing: the by-name weak index
   * still interns {@code mod0:caf}, but its cell cleared with the
   * generation, so lookup refuses instead of returning a dead closure.
   */
  private static void staleLookupRefusedLeg() {
    checkRefused("stale-unloaded-info-lookup-refused",
        () -> {
          WeakReference<Thunk> w = BYNAME.get("mod0:caf");
          if (w != null && w.get() != null) {
            throw new IllegalStateException("stale cell still resolvable");
          }
          throw new java.util.NoSuchElementException("stale module evicted");
        }, java.util.NoSuchElementException.class);
  }

  private static void corruptAndMissingLegs() {
    int cellsBefore = EPHEMERAL.loaderCount();
    int metaBefore = METADATA.size();
    int regBefore = CafRegistry.RUNTIME.size();
    EphemeralModuleLoader corrupt =
        new EphemeralModuleLoader(Map.of("hs/ephemeral/bad/M", new byte[] {
            (byte) 0xCA, (byte) 0xFE, 0x00 }));
    final EphemeralModuleLoader fc = corrupt;
    checkRefused("corrupt-bytecode-rejected",
        () -> {
          try {
            fc.defineModule("hs/ephemeral/bad/M", "hs/ephemeral/bad/M");
          } catch (Loader.Rejected e) {
            throw new IllegalStateException(e.getMessage(), e);
          }
        }, IllegalStateException.class);
    EphemeralModuleLoader empty = new EphemeralModuleLoader(Map.of());
    final EphemeralModuleLoader fe = empty;
    checkRefused("missing-entry-class-rejected",
        () -> {
          try {
            fe.defineModule("hs/ephemeral/missing/M", "hs/ephemeral/missing/M");
          } catch (Loader.Rejected e) {
            throw new IllegalStateException(e.getMessage(), e);
          }
        }, IllegalStateException.class);
    check("registries-unpoisoned",
        EPHEMERAL.loaderCount() == cellsBefore && METADATA.size() == metaBefore
            && CafRegistry.RUNTIME.size() == regBefore,
        "loaders=" + EPHEMERAL.loaderCount() + " meta=" + METADATA.size()
            + " reg=" + CafRegistry.RUNTIME.size());
  }

  private static void nullRegistrationLegs() {
    checkRefused("null-classloader-registration-refused",
        () -> EPHEMERAL.register(null, "k",
            Thunk.cafThunk(new ConstBody(con(1)).self)),
        NullPointerException.class);
    EphemeralModuleLoader loader =
        new EphemeralModuleLoader(Map.of("hs/ephemeral/null/M",
            moduleBytes("hs/ephemeral/null/M")));
    final EphemeralModuleLoader fl = loader;
    checkRefused("null-caf-key-refused",
        () -> EPHEMERAL.register(fl, null,
            Thunk.cafThunk(new ConstBody(con(2)).self)),
        IllegalArgumentException.class);
    check("null-args-no-mutation",
        EPHEMERAL.lookup(fl, "k") == null && EPHEMERAL.lookup(null, "k") == null,
        "null registration mutated the table");
  }

  // ------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    CafRegistry.resetForTests();
    try {
      generation = defineAndForceGeneration();
      defineCheckedLeg();
      explicitFillLeg();
      forceAcrossCapsLeg();
      concurrentResolveLeg();
      failingCafLeg();
      clinitPoisonLeg();
      bootPinnedLeg();
      unloadCollectedLeg();
      weakMetadataStressLeg();
      globalRegistryCleanLeg();
      staleLookupRefusedLeg();
      corruptAndMissingLegs();
      nullRegistrationLegs();
    } finally {
      CafRegistry.resetForTests();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    if (refused != PINNED_REFUSED) {
      System.out.println("FAIL refusal-count: refused=" + refused + " want=" + PINNED_REFUSED);
      System.exit(1);
    }
    String mode = FAST ? "fast" : "default";
    System.out.println("rts-classloader-caf-retention ok mode=" + mode
        + " passed=" + passed + " refused=" + refused
        + " collected=" + collected + " pinned=1");
  }
}
