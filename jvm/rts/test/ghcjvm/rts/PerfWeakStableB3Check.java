// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.management.ManagementFactory;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 slice {@code perf-weak-stable-b3} (Goal 0005 {@code perf-parity-100pct}): 100%
 * general-purpose RTS fast-path, bytecode-budget and allocation improvements for the
 * weak/stable-pointer/keep-alive slice (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>See the B3 notes in {@link StablePtrOps} (instanceof-first carrier probe with
 * outlined cold refusals), {@link Weak#activationView} (bundled value/action view),
 * {@link Weak#attachLocked} (out-of-line attach staging), {@link WeakTrace.Death}
 * (single-copy delivery backing), and {@link WeakSnapshotTaker} (out-of-line
 * pending supply with a shared empty list). Production deltas under test:
 *
 * <ul>
 *   <li>{@link StablePtrOps#requireRuntimePtr}: the cheap {@code instanceof} runs
 *       before the synchronized system-property lookup, so every lifted/stable call
 *       with a real carrier skips one property-table read; refusal diagnostics move
 *       to {@code faultNonCarrier}/{@code faultForeign} via {@code requireOwned}.</li>
 *   <li>{@link Weak#addC}: the six refusal arms and the newest-first attach staging
 *       move to {@code faultAddC*}/{@code attachLocked}, cutting the hot body from
 *       350B to 250B of instruction bytes.</li>
 *   <li>{@link WeakSnapshotTaker#take}: the per-fiber pending-async projection moves
 *       to {@code supplyPending} with a shared empty list for the common no-pending
 *       shape, cutting the hot body from 352B to 258B with one fewer ArrayList per
 *       empty fiber.</li>
 *   <li>{@link WeakTrace#activateWeaksAgainst}: live keys read value/action through
 *       one bundled monitor take instead of three takes plus the finalizer
 *       pre-read; dead keys keep their single key take with zero new
 *       allocation.</li>
 *   <li>{@link WeakTrace.Death}: the delivery backing is ownership-transferred
 *       behind an unmodifiable view instead of defensively copied, saving one
 *       per-death array copy.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad
 * in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new seams (absent pre-fix),
 *       and the {@code b3-code-*} legs pin the delegation shapes, the outlined
 *       refusals and the 325B budget at the bytecode level (pre-fix sources keep
 *       the property read first, inline the attach/refusals, copy the death
 *       backing, and exceed 325B on {@code addC}/{@code take}, so they fail these
 *       legs first and pass after).</li>
 *   <li>positive (+): weak create/deref/explicit-finalize roundtrips, newest-first
 *       C-finalizer order, live-key activation through the bundled view, dead-key
 *       death with the frozen triple and immutable backing, stable make/deref/
 *       equal/free identity, keep-alive normal completion with stack neutrality,
 *       snapshot assembly with pending and empty-pending fibers, warm ns/op
 *       timings, and the zero-allocation stable deref path.</li>
 *   <li>negative (-): non-Weak/non-Addr addC/deref/finalize shapes, unknown
 *       function addresses, nonzero flags, dead-weak attach, null fibers/lanes,
 *       non-carrier and freed stable carriers, double free, and stale deref all
 *       fail closed deterministically with the exact historical diagnostics.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint -Xverify:all},
 * {@code -XX:TieredStopAtLevel=1} and {@code -XX:+UseCompactObjectHeaders}; every leg
 * is mode-aware and the tally line must match in all four modes.
 */
public final class PerfWeakStableB3Check {
  private PerfWeakStableB3Check() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void check(String name, boolean ok, String reason) {
    if (!ok) {
      FAILURES.add(name + (reason.isEmpty() ? "" : ": " + reason));
      System.out.println("FAIL " + name + (reason.isEmpty() ? "" : " " + reason));
      return;
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void checkQuiet(String name, boolean ok, String reason) {
    check(name, ok, ok ? "" : reason);
  }

  private static void eq(String name, long actual, long expected) {
    if (actual != expected) {
      check(name, false, "expected " + expected + " got " + actual);
      return;
    }
    checks++;
    System.out.println("ok " + name);
  }

  /** True under the interpreter or C1-only tiers (looser timing bounds, no escape analysis). */
  private static final boolean LOW_TIER = isLowTier();

  private static boolean isLowTier() {
    try {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.contains("-Xint") || arg.contains("TieredStopAtLevel=1")) {
          return true;
        }
      }
    } catch (Throwable t) {
      // Fall through to the JIT assumption.
    }
    return false;
  }

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Class-file resource for a possibly nested class (e.g. {@code WeakTrace$Death}). */
  private static String resourceName(Class<?> cls) {
    String name = cls.getName();
    return name.substring(name.lastIndexOf('.') + 1) + ".class";
  }

  /** Count matching invokes in one method body (real compiled .class bytes). */
  private static int countInvokes(Class<?> cls, String method, Opcode op, String owner,
      String... names) throws Exception {
    String resource = resourceName(cls);
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
          throw new IllegalStateException(method + " has no Code attribute");
        }
        CodeModel code = attr;
        int n = 0;
        for (var e : code.elementStream().toList()) {
          if (e instanceof InvokeInstruction ii
              && ii.opcode() == op
              && ii.owner().asInternalName().equals(owner)) {
            for (String name : names) {
              if (ii.name().stringValue().equals(name)) {
                n++;
              }
            }
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Count one opcode in one method body (real compiled .class bytes). */
  private static int countOpcode(Class<?> cls, String method, Opcode op) throws Exception {
    String resource = resourceName(cls);
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
          throw new IllegalStateException(method + " has no Code attribute");
        }
        int n = 0;
        for (CodeElement e : attr.elementStream().toList()) {
          if (e instanceof Instruction i && i.opcode() == op) {
            n++;
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Instruction-byte size of every declared method in one class. */
  private static Map<String, List<Integer>> codeSizes(Class<?> cls) throws Exception {
    String resource = resourceName(cls);
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      ClassModel model = ClassFile.of().parse(bytes);
      Map<String, List<Integer>> out = new HashMap<>();
      for (MethodModel m : model.methods()) {
        int n = 0;
        boolean hasCode = false;
        if (!m.code().isEmpty() && m.code().get() instanceof CodeAttribute attr) {
          hasCode = true;
          for (CodeElement e : attr.elementStream().toList()) {
            if (e instanceof Instruction i) {
              n += i.sizeInBytes();
            }
          }
        }
        if (hasCode) {
          out.computeIfAbsent(m.methodName().stringValue(), k -> new ArrayList<>()).add(n);
        }
      }
      return out;
    }
  }

  /**
   * Cold methods exempt from the 325B per-call budget, with the reason each never runs on the hot
   * path (refusal diagnostics, one-time publication checks, test seams, pass-at-BLOCK drivers that
   * nothing inlines into a hot caller).
   */
  private static final Set<String> COLD_WEAK = Set.of("<init>", "faultMkNull", "faultMkKey",
      "faultMkValue", "faultMkAction", "faultMkNoFinalizerNull", "faultMkNoFinalizerKey",
      "faultMkNoFinalizerValue", "faultFinalizeNonWeak", "faultAddCWeak", "faultAddCFn",
      "faultAddCPtr", "faultAddCEnv", "faultAddCUnknown", "faultAddCFlag", "attachLocked",
      "stageGeneralDueLocked", "runGeneralDueContained", "resetForTest", "peekCFinalizers");

  private static final Set<String> COLD_TRACE = Set.of("<init>", "drive", "traceRoots",
      "pushEdges", "validateCodeLeaf");

  private static final Set<String> COLD_OPS =
      Set.of("<init>", "faultNonCarrier", "faultForeign");

  private static final Set<String> COLD_TAKER = Set.of("<init>", "supplyPending");

  /** Per-call 325B budget sweep over one class; returns the max hot size. */
  private static int budgetSweep(Class<?> cls, Set<String> cold, String tag) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    for (String name : cold) {
      if (!sizes.containsKey(name)) {
        check("b3-code-budget-" + tag, false, "cold-listed " + name + " missing");
        return -1;
      }
    }
    int maxHot = 0;
    String maxName = "";
    for (Map.Entry<String, List<Integer>> e : sizes.entrySet()) {
      if (cold.contains(e.getKey())) {
        continue;
      }
      for (int n : e.getValue()) {
        if (n > maxHot) {
          maxHot = n;
          maxName = e.getKey();
        }
        if (n > 325) {
          check("b3-code-budget-" + tag, false,
              "hot " + e.getKey() + " is " + n + "B > 325B");
          return n;
        }
      }
    }
    check("b3-code-budget-" + tag, true);
    System.out.println("ok b3-code-budget-" + tag + "-maxhot " + maxName + "=" + maxHot + "B");
    checks++;
    return maxHot;
  }

  // ------------------------------------------------- regression: entries

  private static void regressionEntriesPresent() throws Exception {
    try {
      java.lang.reflect.Method m =
          Weak.class.getDeclaredMethod("activationView", Weak.class);
      check("b3-refl-activation-view",
          Modifier.isStatic(m.getModifiers()) && m.getReturnType() == Object[].class);
    } catch (NoSuchMethodException e) {
      check("b3-refl-activation-view", false, "missing bundled value/action view");
    }
    String[] attachSeams =
        {"attachLocked", "faultAddCWeak", "faultAddCFn", "faultAddCPtr", "faultAddCEnv",
            "faultAddCUnknown", "faultAddCFlag"};
    boolean attachCold = true;
    for (String name : attachSeams) {
      try {
        java.lang.reflect.Method m;
        if (name.equals("attachLocked")) {
          m = Weak.class.getDeclaredMethod(name, Weak.class, Addr.class, Addr.class, long.class,
              Addr.class);
        } else {
          m = Weak.class.getDeclaredMethod(name, Fiber.class);
        }
        attachCold &= Modifier.isPrivate(m.getModifiers())
            && Modifier.isStatic(m.getModifiers());
      } catch (NoSuchMethodException e) {
        attachCold = false;
      }
    }
    checkQuiet("b3-refl-attach-cold", attachCold,
        "an out-of-line addC attach/refusal helper is missing");
    try {
      java.lang.reflect.Method m = WeakSnapshotTaker.class.getDeclaredMethod("supplyPending",
          RootSnapshot.Builder.class, Fiber.class);
      check("b3-refl-supply-pending",
          Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-supply-pending", false, "missing out-of-line pending supply");
    }
    try {
      java.lang.reflect.Method m =
          StablePtrOps.class.getDeclaredMethod("requireOwned", StableTable.StablePtr.class);
      check("b3-refl-require-owned",
          Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-require-owned", false, "missing hot ownership probe");
    }
    boolean carrierFaults = true;
    for (String name : new String[] {"faultNonCarrier", "faultForeign"}) {
      try {
        java.lang.reflect.Method m = StablePtrOps.class.getDeclaredMethod(name,
            name.equals("faultNonCarrier") ? new Class<?>[] {Object.class}
                : new Class<?>[] {StableTable.StablePtr.class});
        carrierFaults &= Modifier.isPrivate(m.getModifiers())
            && Modifier.isStatic(m.getModifiers());
      } catch (NoSuchMethodException e) {
        carrierFaults = false;
      }
    }
    checkQuiet("b3-refl-carrier-faults", carrierFaults,
        "an outlined stable-carrier refusal is missing");
    try {
      java.lang.reflect.Constructor<WeakTrace.Death> ctor = WeakTrace.Death.class
          .getDeclaredConstructor(Weak.class, Object.class, Object.class, Object.class, List.class);
      check("b3-refl-death-ctor", ctor != null);
    } catch (NoSuchMethodException e) {
      check("b3-refl-death-ctor", false, "Death delivery root shape moved");
    }
  }

  // ------------------------------------------------- regression: code shapes

  private static void regressionCodeShapes() throws Exception {
    boolean ownedFirst = countInvokes(StablePtrOps.class, "requireRuntimePtr",
            Opcode.INVOKESTATIC, "java/lang/Boolean", "getBoolean")
        <= 1
        && countInvokes(StablePtrOps.class, "requireRuntimePtr",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrOps", "requireOwned")
            == 1
        && countOpcode(StablePtrOps.class, "requireRuntimePtr", Opcode.INVOKEDYNAMIC) == 0;
    checkQuiet("b3-code-carrier-probe", ownedFirst,
        "requireRuntimePtr must probe instanceof first with outlined refusals");
    boolean attachStaged = countInvokes(Weak.class, "addC",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Weak", "attachLocked")
        == 1
        && countInvokes(Weak.class, "addC",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Weak", "faultAddCWeak")
            == 1
        && countOpcode(Weak.class, "addC", Opcode.INVOKEDYNAMIC) == 0;
    checkQuiet("b3-code-attach-staged", attachStaged,
        "addC must stage the attach with no hot string concatenation");
    boolean takeStaged = countInvokes(WeakSnapshotTaker.class, "take",
            Opcode.INVOKESTATIC, "ghcjvm/rts/WeakSnapshotTaker", "supplyPending")
        == 1;
    checkQuiet("b3-code-take-staged", takeStaged,
        "take must delegate the per-fiber pending supply");
    boolean viewBundled = countInvokes(WeakTrace.class, "activateWeaksAgainst",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Weak", "activationView")
        == 1;
    checkQuiet("b3-code-view-bundled", viewBundled,
        "activation must read value/action through the bundled view");
    boolean singleCopy = countInvokes(WeakTrace.Death.class, "<init>",
            Opcode.INVOKESTATIC, "java/util/Collections", "unmodifiableList")
        == 1
        && countInvokes(WeakTrace.Death.class, "<init>",
            Opcode.INVOKESTATIC, "java/util/List", "copyOf")
            == 0;
    checkQuiet("b3-code-death-single-copy", singleCopy,
        "Death must wrap the transferred backing with no defensive copy");
    budgetSweep(Weak.class, COLD_WEAK, "weak");
    budgetSweep(WeakTrace.class, COLD_TRACE, "trace");
    budgetSweep(StablePtrOps.class, COLD_OPS, "ops");
    budgetSweep(StableTable.class, Set.of("<init>"), "table");
    budgetSweep(WeakSnapshotTaker.class, COLD_TAKER, "taker");
    budgetSweep(KeepAlive.class, Set.of("<init>"), "keepalive");
  }

  // ------------------------------------------------- positive: fixtures

  private static final Info BOX_INFO =
      Info.constructor("B3.Box", 1, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("B3.Unit", 1, new byte[0]);

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Con unit() {
    return new Con.C0(UNIT_INFO);
  }

  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "b3-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during b3 check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Park a fiber on an empty MVar through the real park path. */
  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  private static void weakRoundtripLegs() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object key = box("k");
    Object val = box("v");
    Object action = act();
    int st = Weak.mk(f, key, val, action);
    check("b3-pos-mk", st == Abi.RETURN && f.r[0] instanceof Weak, "status=" + st);
    Weak w = (Weak) f.r[0];
    check("b3-pos-registry", Weak.registrySize() == 1, "size=" + Weak.registrySize());
    int d = Weak.deRef(f, w);
    check("b3-pos-deref-live",
        d == Abi.RETURN && f.w[0] == 1 && f.r[0] == val, "w0=" + f.w[0]);
    Object[] view = Weak.activationView(w);
    check("b3-pos-view-triple", view.length == 3 && view[0] == key && view[1] == val
        && view[2] == action, "view=" + java.util.Arrays.toString(view));
    int fin = Weak.finalizeExplicit(f, w);
    check("b3-pos-finalize-action",
        fin == Abi.RETURN && f.w[0] == 1 && f.r[0] == action, "w0=" + f.w[0]);
    check("b3-pos-finalize-swept", Weak.registrySize() == 0, "size=" + Weak.registrySize());
    int dd = Weak.deRef(f, w);
    check("b3-pos-deref-dead",
        dd == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY, "w0=" + f.w[0]);

    Weak.mkNoFinalizer(f, box("k2"), box("v2"));
    Weak wn = (Weak) f.r[0];
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    check("b3-pos-addc-one",
        Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), wn) == Abi.RETURN
            && f.w[0] == 1,
        "w0=" + f.w[0]);
    check("b3-pos-addc-two",
        Weak.addC(f, free, Addr.nullAddr(), 0L, Addr.nullAddr(), wn) == Abi.RETURN
            && f.w[0] == 1,
        "w0=" + f.w[0]);
    List<Weak.CFinalizer> peek = Weak.peekCFinalizers(wn);
    check("b3-pos-addc-newest-first",
        peek.size() == 2 && peek.get(0).fp == free && peek.get(1).fp == release,
        "size=" + peek.size());
    int finN = Weak.finalizeExplicit(f, wn);
    check("b3-pos-finalize-nofin-action",
        finN == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY, "w0=" + f.w[0]);
    check("b3-pos-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());
  }

  private static void passLegs() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Object k = box("k");
    Object v = box("v");
    Weak.mk(mut, k, v, act());
    Weak w = (Weak) mut.r[0];
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("b3-pos-live-key-nodeaths",
        !live.aborted && live.deaths == 0, "aborted=" + live.aborted);
    check("b3-pos-live-key-deref",
        Weak.deRef(mut, w) == Abi.RETURN && mut.w[0] == 1 && mut.r[0] == v, "w0=" + mut.w[0]);

    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("b3-pos-dead-key-onedeath",
        !dead.aborted && dead.deaths == 1 && dead.deathRecords.size() == 1,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths);
    WeakTrace.Death rec = dead.deathRecords.get(0);
    check("b3-pos-death-triple",
        rec.weak == w && rec.key == k && rec.value == v && rec.action != null, "triple moved");
    boolean immutable = false;
    try {
      rec.cFinalizers.add(null);
    } catch (UnsupportedOperationException e) {
      immutable = true;
    }
    check("b3-pos-death-backing-immutable", immutable, "death backing is mutable");
    check("b3-pos-dead-key-deref",
        Weak.deRef(mut, w) == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY,
        "w0=" + mut.w[0]);
  }

  private static void stableLegs() {
    Object payload = box("payload");
    Object carrier = StablePtrOps.make(payload);
    check("b3-pos-stable-make", carrier instanceof StableTable.StablePtr, String.valueOf(carrier));
    check("b3-pos-stable-deref",
        StablePtrOps.deRef(carrier) == payload, "deref moved");
    check("b3-pos-stable-equal-self", StablePtrOps.equal(carrier, carrier) == 1L, "self != 1");
    Object other = StablePtrOps.make(box("other"));
    try {
      check("b3-pos-stable-equal-other", StablePtrOps.equal(carrier, other) == 0L, "other != 0");
    } finally {
      StablePtrOps.free(other);
    }
    StablePtrOps.free(carrier);
    boolean stale = false;
    try {
      StablePtrOps.deRef(carrier);
    } catch (IllegalStateException e) {
      stale = e.getMessage() != null && e.getMessage().contains("stale StablePtr");
    }
    check("b3-pos-stable-stale-deref", stale, "freed carrier dereferenced");
    boolean doubleFree = false;
    try {
      StablePtrOps.free(carrier);
    } catch (IllegalStateException e) {
      doubleFree = e.getMessage() != null && e.getMessage().contains("stale StablePtr");
    }
    check("b3-pos-stable-double-free", doubleFree, "double free went silent");
  }

  private static final class KeepAction extends Code {
    final Object result;
    int calls;
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "b3-keep", 0, 0, 1, 0, 0);

    KeepAction(Object result) {
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class KeepInvoke extends Code {
    private final Object kept;
    private final Object action;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "b3-keep-caller", 0, 0, 0, 0);

    KeepInvoke(Object kept, Object action) {
      this.kept = kept;
      this.action = action;
    }

    @Override
    public int run(int label, Fiber f) {
      return KeepAlive.apply(f, kept, action);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void keepAliveLegs() {
    Object kept = box("kept");
    Object result = box("result");
    KeepAction action = new KeepAction(result);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    f.pushInfo(Stop.frame(0, 1));
    f.next = new KeepInvoke(kept, action.self).self;
    int st = Dispatcher.run(f);
    check("b3-pos-keep-done", st == Abi.DONE && f.r[0] == result && action.calls == 1,
        "status=" + st + " calls=" + action.calls);
    check("b3-pos-keep-stack-clear", f.stackDepthRefs() == 0, "depth=" + f.stackDepthRefs());
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during b3 taker leg");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static void takerLegs() throws Exception {
    Scheduler s = new Scheduler(1);
    s.attachProgram(new Linker(java.util.Map.of()));
    Info entry = Info.block(new NeverCode(), 0, Abi.FUNCTION, "b3-taker-root", 0, 0, 0, 0);
    Fiber f = s.newRoot(0, 1000, 64, false, entry, false);
    Object key = new Object();
    f.writeHandoffRef0(key);
    HsException pe = new HsException("b3-pend", new Object());
    f.enqueueAsync(new AsyncReq(9L, pe, "b3"));
    Object kept = new Object();
    StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr(kept);
    try {
      RootSnapshot snap = WeakSnapshotTaker.take(s);
      check("b3-pos-taker-fibers",
          snap.fibers().size() == 1 && snap.fibers().get(0).rRegs[0] == key, "fibers moved");
      check("b3-pos-taker-pending",
          snap.fibers().get(0).pendingAsyncExceptions.size() == 1
              && snap.fibers().get(0).pendingAsyncExceptions.get(0) == pe,
          "pending moved");
      check("b3-pos-taker-stable",
          snap.stablePtrs().size() == 1 && snap.stablePtrs().get(0).referent == kept, "stable moved");
    } finally {
      StableTable.RUNTIME.free(sp.id);
    }

    Scheduler empty = new Scheduler(1);
    empty.attachProgram(new Linker(java.util.Map.of()));
    Fiber g = empty.newRoot(0, 1000, 64, false, entry, false);
    g.writeHandoffRef0(new Object());
    RootSnapshot snap2 = WeakSnapshotTaker.take(empty);
    check("b3-pos-taker-empty-pending",
        snap2.fibers().size() == 1
            && snap2.fibers().get(0).pendingAsyncExceptions.isEmpty(),
        "empty-pending shape moved");
  }

  // ------------------------------------------------- positive: perf + alloc

  private static void perfLegs() {
    Object payload = box("payload");
    Object carrier = StablePtrOps.make(payload);
    for (int i = 0; i < 2000; i++) {
      if (StablePtrOps.deRef(carrier) != payload) {
        throw new AssertionError("stable deref moved under load");
      }
    }
    long t0 = System.nanoTime();
    int derefRounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < derefRounds; i++) {
      if (StablePtrOps.deRef(carrier) != payload) {
        throw new AssertionError("stable deref moved under load");
      }
    }
    long derefNs = (System.nanoTime() - t0) / derefRounds;
    System.out.println("ok b3-perf-stable-deref-ns " + derefNs);
    checks++;
    check("b3-perf-stable-deref", derefNs < 100_000, "deref " + derefNs + "ns/op over budget");
    StablePtrOps.free(carrier);

    Fiber f = fresh();
    for (int i = 0; i < 500; i++) {
      Weak.mkNoFinalizer(f, box("k"), box("v"));
      Weak.finalizeExplicit(f, f.r[0]);
    }
    t0 = System.nanoTime();
    int weakRounds = LOW_TIER ? 200 : 2000;
    for (int i = 0; i < weakRounds; i++) {
      Weak.mkNoFinalizer(f, box("k"), box("v"));
      Object ww = f.r[0];
      if (Weak.deRef(f, ww) != Abi.RETURN || f.w[0] != 1) {
        throw new AssertionError("weak cycle moved under load");
      }
      Weak.finalizeExplicit(f, ww);
    }
    long weakNs = (System.nanoTime() - t0) / weakRounds;
    System.out.println("ok b3-perf-weak-cycle-ns " + weakNs);
    checks++;
    long weakBudget = LOW_TIER ? 500_000 : 100_000;
    check("b3-perf-weak-cycle", weakNs < weakBudget, "cycle " + weakNs + "ns/op over budget");
    check("b3-perf-weak-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());
  }

  private static void allocLegs() {
    if (!THREAD_MX.isThreadAllocatedMemorySupported()) {
      check("b3-alloc-supported", false, "thread allocated memory unsupported");
      return;
    }
    allocatedBytes();
    Object payload = box("payload");
    Object carrier = StablePtrOps.make(payload);
    try {
      for (int i = 0; i < 2000; i++) {
        StablePtrOps.deRef(carrier);
      }
      long t0 = allocatedBytes();
      for (int i = 0; i < 10000; i++) {
        StablePtrOps.deRef(carrier);
      }
      long derefDelta = allocatedBytes() - t0;
      check("b3-alloc-stable-deref-clean", derefDelta == 0, "deref allocated " + derefDelta + "B");
    } finally {
      StablePtrOps.free(carrier);
    }
  }

  // ------------------------------------------------- negative: refusals

  private static void faultLeg(String name, Fiber f, int status, String fragment) {
    check(name, status == Abi.FAULT && f.faultMessage() != null
        && f.faultMessage().contains(fragment), "status=" + status + " msg=" + f.faultMessage());
  }

  private static void negativeLegs() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object key = box("k");
    Object val = box("v");
    Object action = act();
    faultLeg("b3-neg-mk-null-key", f, Weak.mk(f, null, val, action), "non-null key");
    faultLeg("b3-neg-mk-null-action", f, Weak.mk(f, key, val, null), "non-null key, value");
    faultLeg("b3-neg-mk-plain-key", f, Weak.mk(f, new Object(), val, action),
        "must be a heap object");
    faultLeg("b3-neg-mk-con-action", f, Weak.mk(f, key, val, unit()), "must be callable");
    faultLeg("b3-neg-mknofin-null", f, Weak.mkNoFinalizer(f, key, null), "non-null key and value");
    faultLeg("b3-neg-deref-nonweak", f, Weak.deRef(f, new Object()), "non-Weak value");
    faultLeg("b3-neg-finalize-nonweak", f, Weak.finalizeExplicit(f, "w"), "non-Weak value");
    boolean nullFiber = false;
    try {
      Weak.mk(null, key, val, action);
    } catch (NullPointerException e) {
      nullFiber = true;
    }
    check("b3-neg-null-fiber", nullFiber, "null fiber went silent");

    Weak.mkNoFinalizer(f, key, val);
    Weak w = (Weak) f.r[0];
    Addr release = LibdwDisabled.poolReleaseAddress();
    faultLeg("b3-neg-addc-nonweak", f,
        Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), new Object()), "non-Weak value");
    faultLeg("b3-neg-addc-nonaddr-fn", f,
        Weak.addC(f, "release", Addr.nullAddr(), 0L, Addr.nullAddr(), w), "not an Addr");
    faultLeg("b3-neg-addc-nonaddr-ptr", f,
        Weak.addC(f, release, "ptr", 0L, Addr.nullAddr(), w), "not an Addr");
    faultLeg("b3-neg-addc-nonaddr-env", f,
        Weak.addC(f, release, Addr.nullAddr(), 0L, Long.valueOf(3), w), "not an Addr");
    faultLeg("b3-neg-addc-unknown-fn", f,
        Weak.addC(f, Addr.pure(0xDEADL), Addr.nullAddr(), 0L, Addr.nullAddr(), w),
        "unknown function address");
    faultLeg("b3-neg-addc-nonzero-flag", f,
        Weak.addC(f, release, Addr.nullAddr(), 1L, Addr.nullAddr(), w), "nonzero flag");
    check("b3-neg-addc-refused-no-prepend", Weak.peekCFinalizers(w).isEmpty(), "prepended refused");
    Weak.finalizeExplicit(f, w);
    int deadAdd = Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("b3-neg-addc-dead",
        deadAdd == Abi.RETURN && f.w[0] == 0 && Weak.peekCFinalizers(w).isEmpty(),
        "w0=" + f.w[0]);

    boolean nonCarrier = false;
    try {
      StablePtrOps.deRef(new Object());
    } catch (IllegalStateException e) {
      nonCarrier = e.getMessage() != null && e.getMessage().contains("non-StablePtr carrier");
    }
    check("b3-neg-stable-non-carrier", nonCarrier, "non-carrier dereferenced");
    boolean nullCarrier = false;
    try {
      StablePtrOps.equal(null, null);
    } catch (IllegalStateException e) {
      nullCarrier = e.getMessage() != null && e.getMessage().contains("non-StablePtr carrier");
    }
    check("b3-neg-stable-null-carrier", nullCarrier, "null carrier compared");
    boolean nullMake = false;
    try {
      StablePtrOps.make(null);
    } catch (IllegalStateException e) {
      nullMake = e.getMessage() != null && e.getMessage().contains("null payload");
    }
    check("b3-neg-stable-null-make", nullMake, "null payload made");
    check("b3-neg-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());
  }

  // ------------------------------------------------- driver

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      regressionEntriesPresent();
    } catch (Throwable t) {
      check("b3-refl-ran", false, t.toString());
    }
    try {
      regressionCodeShapes();
    } catch (Throwable t) {
      check("b3-code-ran", false, t.toString());
    }
    try {
      weakRoundtripLegs();
    } catch (Throwable t) {
      check("b3-weak-ran", false, t.toString());
    }
    try {
      passLegs();
    } catch (Throwable t) {
      check("b3-pass-ran", false, t.toString());
    }
    try {
      stableLegs();
    } catch (Throwable t) {
      check("b3-stable-ran", false, t.toString());
    }
    try {
      keepAliveLegs();
    } catch (Throwable t) {
      check("b3-keep-ran", false, t.toString());
    }
    try {
      takerLegs();
    } catch (Throwable t) {
      check("b3-taker-ran", false, t.toString());
    }
    try {
      perfLegs();
    } catch (Throwable t) {
      check("b3-perf-ran", false, t.toString());
    }
    try {
      allocLegs();
    } catch (Throwable t) {
      check("b3-alloc-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-weak-stable-b3-triad (" + checks + " checks)");
    }
    return n;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }
}
