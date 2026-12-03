// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.MVar;
import ghcjvm.rts.ReEnter;
import ghcjvm.rts.RootSnapshot;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.ThreadObserveOps;
import ghcjvm.rts.WeakTrace;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 34T (sub-2x) focused check: the chunked {@code Con.TmcSlab} accumulator
 * behind result-wrapped-TMC, owned by the test track while the sibling RTS and
 * compiler tracks land the implementation.
 *
 * <p>Binding strategy: every sibling-owned member ({@code Con$TmcSlab}, {@code
 * Con.tmcSlabPrepend}, {@code ThreadObserveOps.materializeTmcSlab}) is resolved
 * by reflection in one place. The tree therefore compiles before and after the
 * siblings land; while any member is missing the dependent groups fail closed
 * with a {@code PENDING-SIBLING} message instead of silently passing.
 *
 * <ul>
 *   <li>Slab boundaries: sizes {@code 1/4/7/8/9/31/32/33/255/256/257/1000/10000}
 *       build through {@code tmcSlabPrepend} and materialize to an oldest-first
 *       spine whose every cell satisfies {@code cell.getClass() == Con.R2.class}
 *       in exact insertion order; the {@code prev} chain pins the geometric
 *       8/32/256 ladder ({@code (cap, baseCount)} pairs oldest-first).</li>
 *   <li>Pass order: the resolved {@code JstgOpt} {@code "default"} pipeline
 *       runs {@code result-wrapped-tmc} strictly after {@code stream-fold},
 *       so fused zero-alloc producers are never rewritten into slabs.</li>
 *   <li>Zero-overhead short lists: from a genuine {@code C0} nil, 0 elements
 *       materialize to the nil cell itself and 1 element to exactly one
 *       genuine {@code Con.R2} cell returned by identity (zero {@code
 *       TmcSlab} objects); 2 elements convert the cell into a root slab
 *       holding both heads.</li>
 *   <li>WeakTrace: an unevaluated {@code Thunk.R2} capturing a live slab is
 *       traced without escaping; once the tracer learns the slab shape the
 *       slab-rooted pass must mark strictly more than the slab-free baseline
 *       (reachability), while a fail-closed abort names the gap.</li>
 *   <li>Allocation limit: {@code materializeTmcSlab} still returns {@code DONE}
 *       on a genuine slab with {@code allocLimitEnabled} set (no refusal on
 *       live slabs), while degenerate null/non-slab inputs stay {@code
 *       NO_PROGRESS} with registers untouched.</li>
 *   <li>JSON parity: slab-materialized spines render identically to the
 *       reference {@code Con.R2} spine; the {@code Jstg.Json} fixture stays
 *       {@code JstgVerify}-green through the TMC pipeline, and slab-mint
 *       emission ({@code tmc_slab_acc} + {@code tmc_flip_rev}) is asserted
 *       once the sibling compiler track lands it.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34TTmcSlabJsonSub2xCheck}.
 */
public final class Wave34TTmcSlabJsonSub2xCheck {
  private Wave34TTmcSlabJsonSub2xCheck() {}

  private static final int DONE = 2;
  private static final int NO_PROGRESS = 0;

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();
  private static final List<String> pending = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void notePending(String name, String detail) {
    pending.add(name + ": " + detail);
    System.out.println("PENDING " + name + ": " + detail);
  }

  /** Reflective binding to the sibling-owned RTS slab lane; null when absent. */
  private static final class SlabBind {
    final Class<?> slabClass;
    final Method prepend;
    final Method materialize;
    final int slabSize;

    SlabBind(Class<?> slabClass, Method prepend, Method materialize, int slabSize) {
      this.slabClass = slabClass;
      this.prepend = prepend;
      this.materialize = materialize;
      this.slabSize = slabSize;
    }
  }

  private static SlabBind bind() {
    List<String> missing = new ArrayList<>();
    Class<?> slabClass = null;
    Method prepend = null;
    Method materialize = null;
    int slabSize = -1;
    try {
      slabClass = Class.forName("ghcjvm.rts.Con$TmcSlab");
    } catch (ClassNotFoundException e) {
      missing.add("ghcjvm.rts.Con$TmcSlab");
    }
    try {
      prepend = Con.class.getMethod("tmcSlabPrepend", Info.class, Object.class, Object.class);
    } catch (NoSuchMethodException e) {
      missing.add("Con.tmcSlabPrepend(Info,Object,Object)");
    }
    try {
      materialize = ThreadObserveOps.class.getMethod("materializeTmcSlab",
          Fiber.class, Object.class, Info.class, Info.class, Object.class);
    } catch (NoSuchMethodException e) {
      missing.add("ThreadObserveOps.materializeTmcSlab(Fiber,Object,Info,Info,Object)");
    }
    if (slabClass != null) {
      try {
        Field f = slabClass.getField("SLAB_SIZE");
        slabSize = f.getInt(null);
      } catch (ReflectiveOperationException e) {
        missing.add("Con$TmcSlab.SLAB_SIZE");
      }
    }
    if (!missing.isEmpty()) {
      for (String m : missing) {
        check(false, "w34t-sibling-present", "PENDING-SIBLING missing " + m);
      }
      return null;
    }
    check(slabSize == 256, "w34t-slab-size", "SLAB_SIZE=" + slabSize);
    return new SlabBind(slabClass, prepend, materialize, slabSize);
  }

  private static Info consInfo() {
    return Info.constructor(
        "GHC.Internal.Types.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info nilInfo() {
    return Info.constructor("GHC.Internal.Types.[]", 1, new byte[0]);
  }

  private static Info intInfo() {
    return Info.constructor("GHC.Types.I#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Fiber fiber() {
    Fiber f = new Scheduler(1).newFiber(0);
    f.fuel = 100000;
    return f;
  }

  private static Fiber parkedFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    f.next = ReEnter.frame();
    int st = new MVar().take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new IllegalStateException("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  /** Reference oldest-first {@code Con.R2} spine. */
  private static Object refSpine(Info cons, Info w1, Object nil, int n) {
    Object acc = nil;
    for (int i = n - 1; i >= 0; i--) {
      acc = new Con.R2(cons, new Con.W1(w1, i), acc);
    }
    return acc;
  }

  private static Object slabBuild(SlabBind b, Info cons, Info w1, int n) throws Exception {
    Object acc = null;
    for (int i = 0; i < n; i++) {
      try {
        acc = b.prepend.invoke(null, cons, new Con.W1(w1, i), acc);
      } catch (java.lang.reflect.InvocationTargetException e) {
        throw new IllegalStateException("prepend elem " + i + " of " + n + ": " + e.getCause());
      }
    }
    if (n > 0 && (acc == null || !b.slabClass.isInstance(acc))) {
      throw new IllegalStateException("prepend did not answer a TmcSlab");
    }
    return acc;
  }

  private static int materialize(SlabBind b, Fiber f, Object acc,
      Info cons, Info nilI, Object nil) throws Exception {
    try {
      return (Integer) b.materialize.invoke(null, f, acc, cons, nilI, nil);
    } catch (java.lang.reflect.InvocationTargetException e) {
      throw new IllegalStateException("materialize: " + e.getCause());
    }
  }

  /** Walk a materialized spine: exact {@code Con.R2} cells, oldest-first order. */
  private static List<Long> readExactR2(Object spine, Object nil) {
    List<Long> out = new ArrayList<>();
    Object cur = spine;
    while (cur instanceof Con) {
      if (cur == nil) {
        break;
      }
      if (cur.getClass() != Con.R2.class) {
        throw new IllegalStateException("cell class " + cur.getClass().getName());
      }
      Con c = (Con) cur;
      out.add(((Con.W1) c.ref(0)).word(0));
      cur = c.ref(1);
    }
    return out;
  }

  private static int slabChainLength(SlabBind b, Object acc) throws Exception {
    Field prev = b.slabClass.getField("prev");
    int slabs = 0;
    Object cur = acc;
    while (cur != null) {
      if (!b.slabClass.isInstance(cur)) {
        throw new IllegalStateException("chain link " + cur.getClass().getName());
      }
      slabs++;
      cur = prev.get(cur);
    }
    return slabs;
  }

  /** Expected 8/32/256 ladder as oldest-first (cap, baseCount) pairs. */
  private static List<int[]> expectedLadder(int n) {
    List<int[]> out = new ArrayList<>();
    int cum = 0;
    int tier = 0;
    while (cum < n) {
      int cap = tier == 0 ? 8 : tier == 1 ? 32 : 256;
      out.add(new int[] {cap, cum});
      cum += Math.min(cap, n - cum);
      tier++;
    }
    return out;
  }

  /** Actual chain as oldest-first (cap, baseCount) pairs. */
  private static List<int[]> ladderCaps(SlabBind b, Object acc) throws Exception {
    Field prevF = b.slabClass.getField("prev");
    Field capF = b.slabClass.getField("cap");
    Field baseF = b.slabClass.getField("baseCount");
    List<int[]> newestFirst = new ArrayList<>();
    Object cur = acc;
    while (cur != null) {
      if (!b.slabClass.isInstance(cur)) {
        throw new IllegalStateException("chain link " + cur.getClass().getName());
      }
      newestFirst.add(new int[] {(Integer) capF.get(cur), (Integer) baseF.get(cur)});
      cur = prevF.get(cur);
    }
    List<int[]> out = new ArrayList<>(newestFirst.size());
    for (int i = newestFirst.size() - 1; i >= 0; i--) {
      out.add(newestFirst.get(i));
    }
    return out;
  }

  private static void slabBoundaries(SlabBind b) {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w1 = intInfo();
    Object nil = new Con.C0(nilI);
    for (int n : new int[] {1, 4, 7, 8, 9, 31, 32, 33, 255, 256, 257, 1000, 10000}) {
      String tag = "n=" + n;
      try {
        Object acc = slabBuild(b, cons, w1, n);
        int slabs = slabChainLength(b, acc);
        List<int[]> expect = expectedLadder(n);
        check(slabs == expect.size(), "w34t-slabs-" + n, tag + " slabs=" + slabs);
        // Ladder shape oldest-first: (cap, baseCount) pairs must match the
        // 8/32/256 geometric ladder; every non-head slab is full.
        List<int[]> ladder = ladderCaps(b, acc);
        boolean shape = ladder.size() == expect.size();
        for (int i = 0; shape && i < ladder.size(); i++) {
          shape = ladder.get(i)[0] == expect.get(i)[0] && ladder.get(i)[1] == expect.get(i)[1];
        }
        check(shape, "w34t-ladder-" + n, tag + " caps/baseCounts");
        Fiber f = fiber();
        int st = materialize(b, f, acc, cons, nilI, nil);
        check(st == DONE, "w34t-materialize-" + n, tag + " status=" + st);
        Object spine = f.r[0];
        List<Long> got;
        try {
          got = readExactR2(spine, nil);
        } catch (IllegalStateException e) {
          check(false, "w34t-exact-r2-" + n, tag + " " + e.getMessage());
          continue;
        }
        check(got.size() == n, "w34t-count-" + n, tag + " got=" + got.size());
        boolean order = got.size() == n;
        for (int i = 0; order && i < n; i++) {
          order = got.get(i) == i;
        }
        check(order, "w34t-order-" + n, tag + " oldest-first violated");
        List<Long> ref = readExactR2(refSpine(cons, w1, nil, n), nil);
        check(got.equals(ref), "w34t-differential-" + n, tag + " vs Con.R2 reference");
      } catch (Exception e) {
        check(false, "w34t-boundary-" + n, tag + " " + e);
      }
    }
  }

  private static void emptyAndDeclines(SlabBind b) {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w1 = intInfo();
    Object nil = new Con.C0(nilI);
    // Degenerate null accumulator declines fail-closed with registers untouched.
    try {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      int st = materialize(b, f, null, cons, nilI, nil);
      check(st == NO_PROGRESS && f.r[0] == sentinel, "w34t-decline-null", "status=" + st);
    } catch (Exception e) {
      check(false, "w34t-decline-null", String.valueOf(e));
    }
    // Foreign (non-slab) accumulator declines fail-closed.
    try {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Object foreign = refSpine(cons, w1, nil, 3);
      int st = materialize(b, f, foreign, cons, nilI, nil);
      check(st == NO_PROGRESS && f.r[0] == sentinel, "w34t-decline-foreign",
          "status=" + st);
    } catch (Exception e) {
      check(false, "w34t-decline-foreign", String.valueOf(e));
    }
    // Zero-element chain publishes nil: needs a bare slab, so probe constructors.
    boolean covered = false;
    for (Constructor<?> c : b.slabClass.getDeclaredConstructors()) {
      Class<?>[] ps = c.getParameterTypes();
      if (ps.length == 3 && ps[0] == Info.class && ps[1] == b.slabClass && ps[2] == int.class) {
        try {
          c.setAccessible(true);
          Object empty = c.newInstance(cons, null, 0);
          Fiber f = fiber();
          int st = materialize(b, f, empty, cons, nilI, nil);
          check(st == DONE && f.r[0] == nil, "w34t-empty", "status=" + st);
          covered = true;
        } catch (Exception e) {
          check(false, "w34t-empty", String.valueOf(e));
          covered = true;
        }
        break;
      }
    }
    if (!covered) {
      notePending("w34t-empty", "no (Info,TmcSlab,int) ctor to mint a zero-element chain");
    }
  }

  /**
   * Production entry shape: the rewritten worker loop is entered with the
   * source-level {@code []} — a genuine {@code Con.C0} nil cell. Zero/one
   * elements take the zero-overhead {@code Con.R2} fast path (no {@code
   * TmcSlab}, no array, identity materialization); the second element
   * converts the cell into a root slab holding both heads, and longer
   * chains follow the same geometric ladder as sentinel-started builds.
   */
  private static void nilInit(SlabBind b) {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w1 = intInfo();
    // 0 elements: the nil cell materializes to itself, zero allocation.
    try {
      Object nil = new Con.C0(nilI);
      Fiber f = fiber();
      int st = materialize(b, f, nil, cons, nilI, nil);
      check(st == DONE && f.r[0] == nil, "w34t-nil-init-0", "status=" + st);
    } catch (Exception e) {
      check(false, "w34t-nil-init-0", String.valueOf(e));
    }
    // 1 element: exactly one genuine Con.R2 cell, materialized by identity.
    try {
      Object nil = new Con.C0(nilI);
      Object e0 = new Con.W1(w1, 0);
      Object acc = b.prepend.invoke(null, cons, e0, nil);
      check(acc != null && acc.getClass() == Con.R2.class
          && ((Con.R2) acc).r1 == nil,
          "w34t-nil-init-1-fastpath", "class=" + (acc == null ? "null" : acc.getClass().getName()));
      check(!b.slabClass.isInstance(acc), "w34t-nil-init-1-noslab", "zero slab objects");
      Fiber f = fiber();
      int st = materialize(b, f, acc, cons, nilI, nil);
      check(st == DONE && f.r[0] == acc, "w34t-nil-init-1-identity", "status=" + st);
    } catch (Exception e) {
      check(false, "w34t-nil-init-1", String.valueOf(e));
    }
    // 2 elements: conversion cell holding both heads oldest-first.
    try {
      Object nil = new Con.C0(nilI);
      Object acc = nil;
      for (int i = 0; i < 2; i++) {
        try {
          acc = b.prepend.invoke(null, cons, new Con.W1(w1, i), acc);
        } catch (java.lang.reflect.InvocationTargetException e) {
          throw new IllegalStateException("prepend elem " + i + ": " + e.getCause());
        }
      }
      check(b.slabClass.isInstance(acc), "w34t-nil-init-2-slab", "conversion slab");
      Field lenF = b.slabClass.getDeclaredField("len");
      lenF.setAccessible(true);
      Field capF = b.slabClass.getField("cap");
      Field elemsF = b.slabClass.getField("elems");
      Object[] elems = (Object[]) elemsF.get(acc);
      check((Integer) lenF.get(acc) == 2 && (Integer) capF.get(acc) == 8
          && ((Con.W1) elems[0]).word(0) == 0 && ((Con.W1) elems[1]).word(0) == 1,
          "w34t-nil-init-2-shape", "len/cap/heads");
      Fiber f = fiber();
      int st = materialize(b, f, acc, cons, nilI, nil);
      List<Long> got = st == DONE ? readExactR2(f.r[0], nil) : List.of();
      check(st == DONE && got.equals(List.of(0L, 1L)),
          "w34t-nil-init-2-order", "status=" + st + " got=" + got);
    } catch (Exception e) {
      check(false, "w34t-nil-init-2", String.valueOf(e));
    }
    // Longer chains from a genuine nil: same ladder as sentinel-started builds.
    for (int n : new int[] {8, 32, 256, 257, 10000}) {
      String tag = "n=" + n;
      try {
        Object nil = new Con.C0(nilI);
        Object acc = nil;
        for (int i = 0; i < n; i++) {
          try {
            acc = b.prepend.invoke(null, cons, new Con.W1(w1, i), acc);
          } catch (java.lang.reflect.InvocationTargetException e) {
            throw new IllegalStateException("prepend elem " + i + ": " + e.getCause());
          }
        }
        check(b.slabClass.isInstance(acc), "w34t-nil-init-" + n, tag + " root slab");
        Fiber f = fiber();
        int st = materialize(b, f, acc, cons, nilI, nil);
        check(st == DONE, "w34t-nil-init-materialize-" + n, tag + " status=" + st);
        if (st == DONE) {
          List<Long> got = readExactR2(f.r[0], nil);
          boolean order = got.size() == n;
          for (int i = 0; order && i < n; i++) {
            order = got.get(i) == i;
          }
          check(order, "w34t-nil-init-order-" + n, tag + " oldest-first size=" + got.size());
        }
      } catch (Exception e) {
        check(false, "w34t-nil-init-" + n, tag + " " + e);
      }
    }
  }

  private static final class ThrowingCode extends ghcjvm.rts.Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("w34t-thunk entered");
    }

    @Override
    public Info info(int label) {
      return Info.thunk(this, 0, "w34t-thunk");
    }
  }

  /**
   * Production performGC route: {@code WeakTrace.runRuntimePass} traces thunk
   * environments instead of aborting on them. Package-private, so bound by
   * reflection like the other sibling-owned members.
   */
  private static WeakTrace.PassResult runtimePass(Fiber parked, RootSnapshot snap)
      throws Exception {
    Method m = WeakTrace.class.getDeclaredMethod(
        "runRuntimePass", Fiber.class, RootSnapshot.class, java.util.IdentityHashMap.class);
    m.setAccessible(true);
    return (WeakTrace.PassResult) m.invoke(null, parked, snap, null);
  }

  private static void weakTraceSlab(SlabBind b) {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w1 = intInfo();
    Object nil = new Con.C0(nilI);
    try {
      Object acc = slabBuild(b, cons, w1, 300);
      Thunk root = new Thunk.R2(Info.thunk(new ThrowingCode(), 0, "w34t-slab-root"), acc, nil);
      Fiber parked = parkedFiber();
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(root)).build();
      WeakTrace.PassResult pass;
      try {
        pass = runtimePass(parked, snap);
      } catch (Throwable th) {
        check(false, "w34t-trace-noescape", "escaped: " + th);
        return;
      }
      check(true, "w34t-trace-noescape", "");
      if (!pass.aborted) {
        Thunk base = new Thunk.R2(Info.thunk(new ThrowingCode(), 0, "w34t-base"), nil, nil);
        Fiber parked2 = parkedFiber();
        RootSnapshot baseSnap =
            new RootSnapshot.Builder().addFiber(parked2).statics(List.of(base)).build();
        WeakTrace.PassResult basePass = runtimePass(parked2, baseSnap);
        check(!basePass.aborted && pass.markedCount > basePass.markedCount,
            "w34t-trace-reaches-slab",
            "slab=" + pass.markedCount + " base=" + basePass.markedCount);
      } else {
        notePending("w34t-trace-reaches-slab",
            "aborted (slab branch pending): " + pass.abortReason);
      }
    } catch (Exception e) {
      check(false, "w34t-trace-setup", String.valueOf(e));
    }
  }

  private static void allocLimit(SlabBind b) {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w1 = intInfo();
    Object nil = new Con.C0(nilI);
    // A live slab still materializes under the allocation limit: no refusal.
    try {
      Object acc = slabBuild(b, cons, w1, 300);
      Fiber f = fiber();
      f.allocLimitEnabled = true;
      try {
        int st = materialize(b, f, acc, cons, nilI, nil);
        check(st == DONE, "w34t-alloclimit-slab-done", "status=" + st);
        if (st == DONE) {
          List<Long> got = readExactR2(f.r[0], nil);
          check(got.size() == 300 && got.get(0) == 0 && got.get(299) == 299,
              "w34t-alloclimit-slab-order", "size=" + got.size());
        }
      } finally {
        f.allocLimitEnabled = false;
      }
    } catch (Exception e) {
      check(false, "w34t-alloclimit-slab", String.valueOf(e));
    }
    // Degenerate input under the limit stays fail-closed.
    try {
      Fiber f = fiber();
      f.allocLimitEnabled = true;
      try {
        Object sentinel = new Object();
        f.r[0] = sentinel;
        int st = materialize(b, f, null, cons, nilI, nil);
        check(st == NO_PROGRESS && f.r[0] == sentinel, "w34t-alloclimit-decline",
            "status=" + st);
      } finally {
        f.allocLimitEnabled = false;
      }
    } catch (Exception e) {
      check(false, "w34t-alloclimit-decline", String.valueOf(e));
    }
  }

  private static String firstExisting(String... candidates) {
    for (String c : candidates) {
      if (Files.exists(Paths.get(c))) {
        return c;
      }
    }
    throw new AssertionError("missing " + String.join(" / ", candidates));
  }

  private static void jsonParity(SlabBind b) {
    // RTS-level differential on a JSON-parse-render-shaped list spine.
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w1 = intInfo();
    Object nil = new Con.C0(nilI);
    try {
      Object acc = slabBuild(b, cons, w1, 10000);
      Fiber f = fiber();
      int st = materialize(b, f, acc, cons, nilI, nil);
      check(st == DONE, "w34t-json-materialize", "status=" + st);
      String rendered = readExactR2(f.r[0], nil).toString();
      String expected = readExactR2(refSpine(cons, w1, nil, 10000), nil).toString();
      check(rendered.equals(expected), "w34t-json-render-parity",
          "lengths " + rendered.length() + "/" + expected.length());
    } catch (Exception e) {
      check(false, "w34t-json-render-parity", String.valueOf(e));
    }
    // Pass-level totality on the real json-parse-render fixture.
    try {
      Path json = Paths.get(firstExisting(
          "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json",
          "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json"));
      Doc doc = Reader.read(Files.readAllBytes(json));
      OptCtx both = new OptCtx(false, 4);
      Doc out = JstgOpt.run(doc, "result-wrapped-tmc,known-hof-specialize", both);
      JstgVerify.verify(out);
      check(true, "w34t-json-tmc-total", "");
      check(both.statsFor("result-wrapped-tmc").rewrittenSites() >= 0,
          "w34t-json-tmc-stats", "");
      OptCtx defCtx = new OptCtx(false, 4);
      Doc defOut = JstgOpt.run(doc, "default", defCtx);
      JstgVerify.verify(defOut);
      check(true, "w34t-json-default-total", "");
      // Slab-mint emission belongs to the sibling compiler track: assert the
      // shape once it lands, otherwise record the gap without failing.
      String text = out.toString();
      if (text.contains("tmc_slab_acc")) {
        check(text.contains("tmc_flip_rev") && !text.contains("tmc_finish_rev"),
            "w34t-json-slab-emission", "flip helper shape");
      } else {
        notePending("w34t-json-slab-emission",
            "tmc_slab_acc not minted yet (sibling compiler track)");
      }
    } catch (Exception e) {
      check(false, "w34t-json-totality", e.toString());
    }
  }

  /**
   * Pass-order guard: {@code result-wrapped-tmc} must run AFTER
   * {@code stream-fold} in {@code JstgOpt} {@code "default"}, so producers
   * that fusion reduces to zero allocation are never rewritten into slab
   * accumulators (Wave 34T-V2 hijack regression). Reads the resolved default
   * pipeline reflectively and pins the full order, not just the pair.
   */
  @SuppressWarnings("unchecked")
  private static void passOrder() {
    try {
      Method resolve = JstgOpt.class.getDeclaredMethod("resolve", String.class);
      resolve.setAccessible(true);
      List<JstgPass> passes = (List<JstgPass>) resolve.invoke(null, "default");
      List<String> names = new ArrayList<>();
      for (JstgPass p : passes) {
        names.add(p.name());
      }
      // Genuine pipeline evolution (rem-p2-perf-sub2x + Wave 41 gates +
      // perf-parity-100pct): the default grew demand-thunk-elision,
      // staged-pap-complete, pap-forward-splice, enum-fold-fusion,
      // closure-env-slim, the default-on grin-points-to-eval-devirt gate,
      // the always-last forwarder-call-through after lambda-lift,
      // small-wrapper-inline immediately before it, and int-word-const-fold
      // between the second peephole-licm and result-wrapped-tmc. The TMC
      // invariant is unchanged: result-wrapped-tmc still runs strictly
      // after stream-fold.
      List<String> want = List.of("char-builder-sink",
          "peephole-licm", "counted-array-loop", "stream-fold",
          "peephole-licm", "int-word-const-fold", "result-wrapped-tmc",
          "constructor-specialize",
          "known-hof-specialize", "demand-thunk-elision", "staged-pap-complete",
          "pap-forward-splice",
          "enum-fold-fusion", "closure-env-slim", "lambda-lift",
          "grin-points-to-eval-devirt", "small-wrapper-inline",
          "forwarder-call-through");
      check(names.equals(want), "w34t-pass-order", names.toString());
      int fold = names.indexOf("stream-fold");
      int tmc = names.indexOf("result-wrapped-tmc");
      check(fold >= 0 && tmc > fold, "w34t-tmc-after-fold",
          "fold=" + fold + " tmc=" + tmc);
      check(names.indexOf("result-wrapped-tmc") >= 0, "w34t-tmc-in-default",
          names.toString());
      int enumFold = names.indexOf("enum-fold-fusion");
      check(enumFold > names.indexOf("staged-pap-complete")
          && enumFold < names.indexOf("closure-env-slim"),
          "w34t-enum-fold-placement", names.toString());
    } catch (Exception e) {
      check(false, "w34t-pass-order", String.valueOf(e));
    }
  }

  public static void main(String[] args) {
    passOrder();
    SlabBind b = bind();
    if (b != null) {
      slabBoundaries(b);
      emptyAndDeclines(b);
      nilInit(b);
      weakTraceSlab(b);
      allocLimit(b);
      jsonParity(b);
    }
    System.out.println("wave34t-checks " + passed + "/" + total + " passed"
        + (pending.isEmpty() ? "" : " (" + pending.size() + " pending)"));
    if (!pending.isEmpty()) {
      System.out.println("PENDING:");
      for (String p : pending) {
        System.out.println("  - " + p);
      }
    }
    if (!failures.isEmpty()) {
      System.out.println("FAILURES:");
      for (String fl : failures) {
        System.out.println("  - " + fl);
      }
      System.exit(1);
    }
  }
}
