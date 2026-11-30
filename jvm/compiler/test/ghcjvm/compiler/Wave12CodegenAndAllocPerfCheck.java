// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AllocationCharge;
import ghcjvm.rts.AllocationCounterOps;
import ghcjvm.rts.Code;
import ghcjvm.rts.ContinueResume;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.ThreadId;
import ghcjvm.rts.WaitEdge;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 12 codegen and allocation-performance check (TODO lines 25 &amp; 26).
 *
 * <p>Pins the W12-4 slices: carrier-local nursery buffering in
 * {@link AllocationCounterOps} plus {@link Dispatcher} enter/flush/exit;
 * multi-constructor allocation-charge coalescing; the canonical
 * {@code I#}/{@code C#} {@code Con.boxInt}/{@code boxChar} seam; hoisted
 * {@code fuel} with a shared spill helper; multi-join mutual-tail-recursion
 * state machines; and cross-module scalar direct calls via
 * {@code imports[idx].invokeDirect*}.
 */
public final class Wave12CodegenAndAllocPerfCheck {
  private Wave12CodegenAndAllocPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    nurseryBuffering();
    coalescing();
    boxSeam();
    fuelHoist();
    multiJoin();
    crossModule();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, ghcjvm.compiler.Jstg.Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static Doc docOf(String module, List<Bind> binds, Map<String, Constructor> ctors,
      Map<String, External> externals) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(false, binds)), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static List<MethodModel> blockMethods(ClassModel cm) {
    List<String> names = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      names.add(m.methodName().stringValue());
    }
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
        // A b<N> with a b<N>$direct twin is a thin wrapper; the logical
        // block is the $direct body (Wave9LoopRegionCheck convention).
        if (!name.contains("$") && names.contains(name + "$direct")) {
          continue;
        }
        out.add(m);
      }
    }
    return out;
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static long countChargeAfterSuccess(byte[] bytes) throws Exception {
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().name().stringValue().equals("chargeAfterSuccess")) {
          n++;
        }
      }
    }
    return n;
  }

  private static List<Long> chargeTotals(byte[] bytes) throws Exception {
    List<Long> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      List<CodeElement> els = codeOf(m);
      for (int i = 0; i < els.size(); i++) {
        if (els.get(i) instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().name().stringValue().equals("chargeAfterSuccess")
            && i > 0 && els.get(i - 1) instanceof ConstantInstruction.LoadConstantInstruction lc) {
          Object c = lc.constantValue();
          if (c instanceof Long l) {
            out.add(l);
          } else if (c instanceof Integer k) {
            out.add((long) k);
          }
        }
      }
    }
    return out;
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static boolean hasNew(byte[] bytes, String klass) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof NewObjectInstruction nw
            && nw.className().asInternalName().equals(klass)) {
          return true;
        }
      }
    }
    return false;
  }

  /** Link one compiled module through the production {@link Linker}. */
  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  /** Run to completion across scheduler-quantum yields; returns yield count. */
  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs) throws Exception {
    Info info = linkEntry(c, module, entry, arity, argReps, resultReps);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  private static final class ChargeBlock extends Code {
    final long bytes;
    final int ret;

    ChargeBlock(long bytes, int ret) {
      this.bytes = bytes;
      this.ret = ret;
    }

    @Override
    public int run(int label, Fiber f) {
      AllocationCharge.chargeAfterSuccess(f, bytes);
      return ret;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "w12-charge", 0, 0, 0, 0);
    }
  }

  // ------------------------------------------------- 1: nursery buffering

  private static void nurseryBuffering() {
    try {
      // Mid-block exactness: buffered charges read back to the byte.
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      AllocationCounterOps.enterNurseryBuffering(f);
      AllocationCounterOps.chargeCurrent(f, 16L);
      AllocationCounterOps.chargeCurrent(f, 24L);
      check("w12: mid-block read is exact", AllocationCounterOps.readCurrent(f) == -40L,
          "read=" + AllocationCounterOps.readCurrent(f));
      check("w12: raw counter untouched while buffering", f.allocCounter.get() == 0L,
          "raw=" + f.allocCounter.get());
      AllocationCounterOps.exitNurseryBuffering(f);
      check("w12: exit flushes to the counter", f.allocCounter.get() == -40L,
          "raw=" + f.allocCounter.get());
      check("w12: post-exit read stays exact", AllocationCounterOps.readCurrent(f) == -40L,
          "read=" + AllocationCounterOps.readCurrent(f));

      // setCurrent zeroes the buffer (equivalent to set(value + offset)).
      Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      AllocationCounterOps.enterNurseryBuffering(g);
      AllocationCounterOps.chargeCurrent(g, 100L);
      AllocationCounterOps.setCurrent(g, -7L);
      check("w12: setCurrent installs the raw value", g.allocCounter.get() == -7L,
          "raw=" + g.allocCounter.get());
      check("w12: setCurrent drops pending arithmetic", AllocationCounterOps.readCurrent(g) == -7L,
          "read=" + AllocationCounterOps.readCurrent(g));
      AllocationCounterOps.exitNurseryBuffering(g);
      check("w12: setCurrent value survives exit", g.allocCounter.get() == -7L,
          "raw=" + g.allocCounter.get());

      // Other-thread self holder flushes first (AllocationCounterCheck shape).
      Scheduler s = new Scheduler(1);
      Fiber cur = s.newFiber(0);
      ThreadId self = ThreadId.forFiber(cur);
      AllocationCounterOps.enterNurseryBuffering(cur);
      AllocationCounterOps.chargeCurrent(cur, 32L);
      AllocationCounterOps.setOther(cur, -9L, self);
      check("w12: setOther self observes buffered charges",
          cur.allocCounter.get() == -9L && AllocationCounterOps.readCurrent(cur) == -9L,
          "raw=" + cur.allocCounter.get());
      AllocationCounterOps.enterNurseryBuffering(cur);
      AllocationCounterOps.chargeCurrent(cur, 11L);
      check("w12: readOther self flushes first", AllocationCounterOps.readOther(cur, self) == -20L,
          "read=" + AllocationCounterOps.readOther(cur, self));
      AllocationCounterOps.exitNurseryBuffering(cur);
      s.shutdown();

      // Two's-complement wrap parity, buffered and direct.
      Fiber w = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      AllocationCounterOps.enterNurseryBuffering(w);
      AllocationCounterOps.chargeCurrent(w, Long.MIN_VALUE);
      AllocationCounterOps.chargeCurrent(w, Long.MIN_VALUE);
      check("w12: buffered wrap parity", AllocationCounterOps.readCurrent(w) == 0L,
          "read=" + AllocationCounterOps.readCurrent(w));
      AllocationCounterOps.exitNurseryBuffering(w);
      check("w12: flushed wrap parity", w.allocCounter.get() == 0L, "raw=" + w.allocCounter.get());
      AllocationCounterOps.chargeCurrent(w, Long.MIN_VALUE);
      check("w12: direct wrap parity", w.allocCounter.get() == Long.MIN_VALUE,
          "raw=" + w.allocCounter.get());

      // Null legs fail fast without touching counters.
      boolean npe = false;
      try {
        AllocationCounterOps.chargeCurrent(null, 1L);
      } catch (NullPointerException expected) {
        npe = true;
      }
      check("w12: null charge fails fast", npe, "no NPE");
      npe = false;
      try {
        AllocationCounterOps.flushBuffered(null);
      } catch (NullPointerException expected) {
        npe = true;
      }
      check("w12: null flush fails fast", npe, "no NPE");

      // Concurrent direct charges linearize (standalone raw fibers).
      concurrentDirectCharges();

      // Dispatcher DONE flush: charges inside run() land on the counter.
      Fiber d = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      ChargeBlock done = new ChargeBlock(48L, Abi.DONE);
      Info doneInfo = done.info(0);
      if (!d.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + d.faultMessage());
      }
      d.pushInfo(Stop.frame(0, 1));
      d.next = doneInfo;
      int st = Dispatcher.run(d);
      check("w12: DONE run status", st == Abi.DONE, "st=" + st);
      check("w12: DONE flushes buffered charges", d.allocCounter.get() == -48L,
          "raw=" + d.allocCounter.get());

      // Dispatcher YIELD flush: scheduler-quantum return leaves nothing buffered.
      Fiber y = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      y.yieldToScheduler = true;
      ChargeBlock yb = new ChargeBlock(25L, Abi.YIELD);
      if (!y.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + y.faultMessage());
      }
      y.pushInfo(Stop.frame(0, 1));
      y.next = yb.info(0);
      int ys = Dispatcher.run(y);
      check("w12: YIELD run status", ys == Abi.YIELD, "st=" + ys);
      check("w12: YIELD flushes buffered charges", y.allocCounter.get() == -25L,
          "raw=" + y.allocCounter.get());

      // allocLimitEnabled sees flushed charges at the safe point.
      allocLimitTrigger();

      // park flushes (WE-1): parking with buffered charges materializes them.
      parkFlush();
    } catch (Throwable t) {
      check("w12: nursery buffering", false, String.valueOf(t));
    }
  }

  private static void concurrentDirectCharges() throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    int threads = 8;
    int perThread = 5000;
    Thread[] ts = new Thread[threads];
    for (int i = 0; i < threads; i++) {
      ts[i] = new Thread(() -> {
        for (int k = 0; k < perThread; k++) {
          AllocationCounterOps.chargeCurrent(f, 8L);
        }
      });
      ts[i].start();
    }
    for (Thread t : ts) {
      t.join();
    }
    long expect = -8L * threads * perThread;
    check("w12: concurrent direct charges linearize", f.allocCounter.get() == expect,
        "raw=" + f.allocCounter.get() + " expect=" + expect);
  }

  private static void allocLimitTrigger() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.allocLimitEnabled = true;
    final int[] calls = {0};
    Code flip = new Code() {
      @Override
      public int run(int label, Fiber ff) {
        calls[0]++;
        if (calls[0] == 1) {
          AllocationCharge.chargeAfterSuccess(ff, 200L);
          return Abi.CONTINUE;
        }
        return Abi.DONE;
      }

      @Override
      public Info info(int label) {
        return Info.block(this, label, Abi.FUNCTION, "w12-limit", 0, 0, 0, 0);
      }
    };
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = flip.info(0);
    int st = Dispatcher.run(f);
    while (st == Abi.YIELD) {
      st = Dispatcher.run(f);
    }
    // The safe-point check must have observed the flushed 200-byte charge
    // and reset the counter to the 300KiB quantum. Without the pre-check
    // flush the raw read would see 0, no trip would fire, and the run would
    // end DONE with the counter at exactly -200.
    check("w12: alloc-limit observes buffered charges",
        f.allocCounter.get() == 300L * 1024L,
        "st=" + st + " raw=" + f.allocCounter.get() + " fault=" + f.faultMessage());
  }

  private static void parkFlush() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.state = FiberState.RUNNING;
    f.next = ContinueResume.frame();
    AllocationCounterOps.enterNurseryBuffering(f);
    AllocationCounterOps.chargeCurrent(f, 64L);
    ghcjvm.rts.Blocker nop = new ghcjvm.rts.Blocker() {
      @Override
      public ghcjvm.rts.Interruptibility interruptibility() {
        return ghcjvm.rts.Interruptibility.UNINTERRUPTIBLE;
      }

      @Override
      public void link(Fiber fiber, WaitEdge edge) {}

      @Override
      public ghcjvm.rts.CancelResult cancel(Fiber fiber, Object token) {
        return ghcjvm.rts.CancelResult.REMOVED;
      }
    };
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.MVAR,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "w12-park", f, 1L);
    Fiber.park(f, nop, edge);
    check("w12: park flushes buffered charges", f.allocCounter.get() == -64L,
        "raw=" + f.allocCounter.get());
    check("w12: parked fiber is BLOCKED", f.state == FiberState.BLOCKED,
        "state=" + f.state);
  }

  // ------------------------------------------------- 2: charge coalescing

  private static final String COALESCE_MODULE = "W12C";

  private static Ident kcIdent(int i) {
    return conIdent("u", COALESCE_MODULE, "K" + i);
  }

  private static Constructor kcCtor(int i) {
    return new Constructor(kcIdent(i), null, i, 1, List.of(Rep.INT), null);
  }

  /** A let binding 4 live boxed constructors, then sums them. */
  private static Doc fourCtorDoc() {
    List<Bind> binds = new ArrayList<>();
    List<Ident> vs = new ArrayList<>();
    for (int i = 0; i < 4; i++) {
      Ident v = lid("kc" + i);
      vs.add(v);
      binds.add(new Bind(localBinder(v, List.of(Rep.LIFTED)),
          new ConRhs("none", kcIdent(i), List.of(new LitArg(intLit(Integer.toString(i + 1)))),
              List.of())));
    }
    // Unbox each constructor in turn (alg cases), innermost sums 1+2+3+4.
    Ident s3 = lid("kcs3");
    Ident t0 = lid("kct0");
    Ident t1 = lid("kct1");
    Ident t2 = lid("kct2");
    Ident t3 = lid("kct3");
    Ident s01 = lid("kcs01");
    Ident s23 = lid("kcs23");
    ghcjvm.compiler.Jstg.Expr sum = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(t0), new VarArg(t1)),
            List.of(Rep.INT), null),
        localBinder(s01, List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(t2), new VarArg(t3)),
                    List.of(Rep.INT), null),
                localBinder(s23, List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("+#"), List.of(new VarArg(s01), new VarArg(s23)),
                            List.of(Rep.INT), null),
                        localBinder(s3, List.of(Rep.INT)),
                        new AltType("prim", 0, null, Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new App(s3, List.of()))))))))));
    ghcjvm.compiler.Jstg.Expr c3 = new CaseE(new App(vs.get(3), List.of()),
        localBinder(lid("kcw3"), List.of(Rep.LIFTED)), new AltType("alg", 0, null, null),
        List.of(new Alt("data", kcIdent(3), null, List.of(localBinder(t3, List.of(Rep.INT))), sum)));
    ghcjvm.compiler.Jstg.Expr c2 = new CaseE(new App(vs.get(2), List.of()),
        localBinder(lid("kcw2"), List.of(Rep.LIFTED)), new AltType("alg", 0, null, null),
        List.of(new Alt("data", kcIdent(2), null, List.of(localBinder(t2, List.of(Rep.INT))), c3)));
    ghcjvm.compiler.Jstg.Expr c1 = new CaseE(new App(vs.get(1), List.of()),
        localBinder(lid("kcw1"), List.of(Rep.LIFTED)), new AltType("alg", 0, null, null),
        List.of(new Alt("data", kcIdent(1), null, List.of(localBinder(t1, List.of(Rep.INT))), c2)));
    ghcjvm.compiler.Jstg.Expr c0 = new CaseE(new App(vs.get(0), List.of()),
        localBinder(lid("kcw0"), List.of(Rep.LIFTED)), new AltType("alg", 0, null, null),
        List.of(new Alt("data", kcIdent(0), null, List.of(localBinder(t0, List.of(Rep.INT))), c1)));
    LetE region = new LetE(false, false, binds, c0);
    Bind entry = fun(gid("u", COALESCE_MODULE, "ko"),
        List.of(localBinder(lid("kseed"), List.of(Rep.INT))), List.of(Rep.INT), region);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    for (int i = 0; i < 4; i++) {
      Constructor c = kcCtor(i);
      ctors.put(c.id().key(), c);
    }
    return docOf(COALESCE_MODULE, List.of(entry), ctors, Map.of());
  }

  private static void coalescing() {
    try {
      Compiled c = compileDoc(fourCtorDoc());
      long sites = countChargeAfterSuccess(c.bytes());
      check("w12: 4-ctor let pays one combined charge", sites == 1, "sites=" + sites);
      List<Long> totals = chargeTotals(c.bytes());
      // One INT field: no pointers, 8 payload bytes -> 2 words -> 16 bytes.
      long expect = 4L * 16L;
      check("w12: combined charge sums exact bytes", totals.size() == 1 && totals.get(0) == expect,
          "totals=" + totals + " expect=" + expect);

      // Single-constructor groups keep the legacy per-site shape.
      List<Bind> one = List.of(new Bind(localBinder(lid("ks"), List.of(Rep.LIFTED)),
          new ConRhs("none", kcIdent(0), List.of(new LitArg(intLit("7"))), List.of())));
      ghcjvm.compiler.Jstg.Expr tail = new CaseE(new App(lid("ks"), List.of()),
          localBinder(lid("ksw"), List.of(Rep.LIFTED)), new AltType("alg", 0, null, null),
          List.of(new Alt("data", kcIdent(0), null,
              List.of(localBinder(lid("kst"), List.of(Rep.INT))),
              new App(lid("kst"), List.of()))));
      LetE region = new LetE(false, false, one, tail);
      Bind entry = fun(gid("u", COALESCE_MODULE, "ko1"),
          List.of(localBinder(lid("kseed1"), List.of(Rep.INT))), List.of(Rep.INT), region);
      Map<String, Constructor> ctors = Map.of(kcCtor(0).id().key(), kcCtor(0));
      Compiled single = compileDoc(docOf(COALESCE_MODULE, List.of(entry), ctors, Map.of()));
      check("w12: 1-ctor let keeps one per-site charge",
          countChargeAfterSuccess(single.bytes()) == 1,
          "sites=" + countChargeAfterSuccess(single.bytes()));
    } catch (Throwable t) {
      check("w12: charge coalescing", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 3: boxInt / boxChar

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Ident charBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "C#");
  }

  private static void boxSeam() {
    try {
      // W21-1 escape-aware routing (Wave 21 Slice 1, pinned independently by
      // Wave21ConFlatAndInlineCaseCheck w21.escape.*): a dynamic box that
      // demonstrably escapes (returned across blocks here) shares the
      // cached box through Con.boxIntW1/boxCharW1 instead of a direct new
      // Con.W1. In-range payloads alias the per-descriptor cache (zero
      // allocation, a genuine win over the old direct leg); out-of-range
      // payloads allocate fresh inside the seam (one box either way, value
      // identical). The W16-6 scalar-replacement shape survives on the
      // local (non-escaping) leg pinned below.
      Ident w = lid("w12w");
      Bind mkI = fun(gid("u", "W12B", "mkI"), List.of(localBinder(w, List.of(Rep.INT))),
          List.of(Rep.LIFTED),
          new ConE(intBoxId(), List.of(new VarArg(w)), List.of(List.of(Rep.INT))));
      Doc iDoc = docOf("W12B", List.of(mkI),
          Map.of(intBoxId().key(),
              new Constructor(intBoxId(), null, 1, 1, List.of(Rep.INT), null)),
          Map.of());
      Compiled ic = compileDoc(iDoc);
      check("w12: escaping dynamic I# shares the cached boxIntW1 seam",
          hasInvoke(ic.bytes(), "ghcjvm/rts/Con", "boxIntW1")
              && !hasNew(ic.bytes(), "ghcjvm/rts/Con$W1")
              && !hasInvoke(ic.bytes(), "ghcjvm/rts/Con", "boxInt"),
          "no boxIntW1 seam");

      // C#: an escaping dynamic payload likewise takes the shared seam.
      Bind mkC = fun(gid("u", "W12B", "mkC"), List.of(localBinder(w, List.of(Rep.INT))),
          List.of(Rep.LIFTED),
          new ConE(charBoxId(), List.of(new VarArg(w)), List.of(List.of(Rep.WORD))));
      Doc cDoc = docOf("W12B", List.of(mkC),
          Map.of(charBoxId().key(),
              new Constructor(charBoxId(), null, 1, 1, List.of(Rep.WORD), null)),
          Map.of());
      Compiled cc = compileDoc(cDoc);
      check("w12: escaping dynamic C# shares the cached boxCharW1 seam",
          hasInvoke(cc.bytes(), "ghcjvm/rts/Con", "boxCharW1")
              && !hasNew(cc.bytes(), "ghcjvm/rts/Con$W1")
              && !hasInvoke(cc.bytes(), "ghcjvm/rts/Con", "boxChar"),
          "no boxCharW1 seam");

      // Local (non-escaping) leg: a dynamic I# box consumed by in-method
      // dispatch keeps the direct new Con.W1 (the W16-6 HotSpot
      // scalar-replacement shape). The outer case carries a
      // default-with-binder arm, which the known-constructor fold refuses
      // (the binder names the scrutinee), so the box materializes once
      // through the non-escaping conApp leg while every use stays in
      // method (same shape Wave21ConFlatAndInlineCaseCheck pins).
      Ident lx = lid("w12lx");
      Ident lb = lid("w12lb");
      Ident lw2 = lid("w12lw2");
      AltType algAlt = new AltType("alg", 0, null, null);
      CaseE localInner = new CaseE(new App(lx, List.of()),
          localBinder(lb, List.of(Rep.LIFTED)), algAlt,
          List.of(new Alt("data", intBoxId(), null,
              List.of(localBinder(lw2, List.of(Rep.INT))),
              new OpE(primop("+#"),
                  List.of(new VarArg(lw2), new LitArg(intLit("1"))),
                  List.of(Rep.INT), null))));
      CaseE localOuter = new CaseE(
          new ConE(intBoxId(), List.of(new VarArg(w)), List.of(List.of(Rep.INT))),
          localBinder(lx, List.of(Rep.LIFTED)), algAlt,
          List.of(new Alt("default", null, null,
              List.of(localBinder(lx, List.of(Rep.LIFTED))), localInner)));
      Bind mkILocal = fun(gid("u", "W12B", "mkILocal"),
          List.of(localBinder(w, List.of(Rep.INT))), List.of(Rep.INT), localOuter);
      Doc iLocalDoc = docOf("W12B", List.of(mkILocal),
          Map.of(intBoxId().key(),
              new Constructor(intBoxId(), null, 1, 1, List.of(Rep.INT), null)),
          Map.of());
      Compiled icLocal = compileDoc(iLocalDoc);
      check("w12: local dynamic I# allocates a direct Con.W1",
          hasNew(icLocal.bytes(), "ghcjvm/rts/Con$W1")
              && !hasInvoke(icLocal.bytes(), "ghcjvm/rts/Con", "boxIntW1"),
          "seam on the local leg kills scalar replacement");

      // Compile-time literals inside the cached range share the
      // zero-allocation box through the concrete-typed seam (each worker
      // keeps a dummy formal: top-level closures need an argument, the
      // literal payload does not reference it).
      Ident wl = lid("w12wl");
      Bind mkILit = fun(gid("u", "W12B", "mkILit"), List.of(localBinder(wl, List.of(Rep.INT))),
          List.of(Rep.LIFTED),
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(List.of(Rep.INT))));
      Doc iLitDoc = docOf("W12B", List.of(mkILit),
          Map.of(intBoxId().key(),
              new Constructor(intBoxId(), null, 1, 1, List.of(Rep.INT), null)),
          Map.of());
      Compiled icLit = compileDoc(iLitDoc);
      check("w12: in-range I# literal shares Con.boxIntW1",
          hasInvoke(icLit.bytes(), "ghcjvm/rts/Con", "boxIntW1")
              && !hasNew(icLit.bytes(), "ghcjvm/rts/Con$W1"),
          "no shared box");

      Bind mkCLit = fun(gid("u", "W12B", "mkCLit"), List.of(localBinder(wl, List.of(Rep.INT))),
          List.of(Rep.LIFTED),
          new ConE(charBoxId(), List.of(new LitArg(intLit("65"))), List.of(List.of(Rep.WORD))));
      Doc cLitDoc = docOf("W12B", List.of(mkCLit),
          Map.of(charBoxId().key(),
              new Constructor(charBoxId(), null, 1, 1, List.of(Rep.WORD), null)),
          Map.of());
      Compiled ccLit = compileDoc(cLitDoc);
      check("w12: in-range C# literal shares Con.boxCharW1",
          hasInvoke(ccLit.bytes(), "ghcjvm/rts/Con", "boxCharW1")
              && !hasNew(ccLit.bytes(), "ghcjvm/rts/Con$W1"),
          "no shared box");

      // Out-of-range literals also bypass the seam: a direct fresh W1.
      Bind mkIBig = fun(gid("u", "W12B", "mkIBig"), List.of(localBinder(wl, List.of(Rep.INT))),
          List.of(Rep.LIFTED),
          new ConE(intBoxId(), List.of(new LitArg(intLit("1000"))), List.of(List.of(Rep.INT))));
      Doc iBigDoc = docOf("W12B", List.of(mkIBig),
          Map.of(intBoxId().key(),
              new Constructor(intBoxId(), null, 1, 1, List.of(Rep.INT), null)),
          Map.of());
      Compiled icBig = compileDoc(iBigDoc);
      // Out-of-range literals escape here, so they share the seam too (the
      // seam allocates fresh inside for out-of-range payloads: still one
      // box, identical value; the legacy direct leg survives only for the
      // local shape pinned above).
      check("w12: out-of-range I# literal shares the boxIntW1 seam",
          hasInvoke(icBig.bytes(), "ghcjvm/rts/Con", "boxIntW1")
              && !hasNew(icBig.bytes(), "ghcjvm/rts/Con$W1")
              && !hasInvoke(icBig.bytes(), "ghcjvm/rts/Con", "boxInt"),
          "direct leg or uncached seam");

      // Legacy (non-canonical unit) construction keeps the new/init path.
      Ident kx = conIdent("u", "W12B", "Kx");
      Bind mkX = fun(gid("u", "W12B", "mkX"), List.of(localBinder(w, List.of(Rep.INT))),
          List.of(Rep.LIFTED),
          new ConE(kx, List.of(new VarArg(w)), List.of(List.of(Rep.INT))));
      Doc xDoc = docOf("W12B", List.of(mkX),
          Map.of(kx.key(), new Constructor(kx, null, 0, 1, List.of(Rep.INT), null)),
          Map.of());
      Compiled xc = compileDoc(xDoc);
      check("w12: legacy unit keeps the new/init path",
          !hasInvoke(xc.bytes(), "ghcjvm/rts/Con", "boxInt")
              && !hasInvoke(xc.bytes(), "ghcjvm/rts/Con", "boxChar"),
          "seam misfired");
    } catch (Throwable t) {
      check("w12: box seam", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 4: fuel hoisting

  private static void fuelHoist() {
    try {
      Compiled c = compileDoc(evenOddDocLit("W12H", ""));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      // The multi-join machine dispatches on the hoisted state word.
      boolean hasTableSwitch = false;
      for (MethodModel m : cm.methods()) {
        for (CodeElement el : codeOf(m)) {
          if (el instanceof TableSwitchInstruction) {
            hasTableSwitch = true;
          }
        }
      }
      check("w12: join machine dispatches via tableswitch", hasTableSwitch, "none");
      // Per-method hoisting (W24 $jvmDirect evolution): every emitted twin
      // (b0$direct, b1, jd0$jvmDirect, jd1$jvmDirect) carries its own
      // entry-load / yield-spill / resume-reload triple, so module totals
      // scale with the deliberately duplicated method count instead of
      // staying at the pre-twin 3/3. The invariant that matters — fuel is
      // touched O(1) times per method at entry/edges, never per backedge —
      // is pinned per method: no method may exceed the hoisted triple.
      int fuelMethods = 0;
      boolean perMethodHoisted = true;
      StringBuilder fuelDetail = new StringBuilder();
      for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
        long g = 0, p = 0;
        for (CodeElement el : codeOf(m)) {
          if (el instanceof FieldInstruction fi
              && fi.field().name().stringValue().equals("fuel")) {
            if (fi.opcode() == Opcode.GETFIELD) {
              g++;
            } else if (fi.opcode() == Opcode.PUTFIELD) {
              p++;
            }
          }
        }
        if (g + p > 0) {
          fuelMethods++;
          if (g > 3 || p > 2) {
            perMethodHoisted = false;
          }
          fuelDetail.append(m.methodName().stringValue())
              .append("=").append(g).append("/").append(p).append(" ");
        }
      }
      check("w12: hoisted fuel keeps field traffic bounded per method",
          perMethodHoisted && fuelMethods <= 4,
          "methods=" + fuelMethods + " " + fuelDetail);
      // Exact accounting across yields: the HoistReload path is exercised by
      // the multi-join execution check (N = 100_000 below).
    } catch (Throwable t) {
      check("w12: fuel hoisting", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 5: multi-join machines

  /**
   * Canonical even/odd: zero arms return unboxed literals, recursive arms
   * tail-call the sibling. N = 100_000 must answer parity exactly.
   */
  private static Doc evenOddDocLit(String module, String sfx) {
    Ident even = lid("even" + sfx);
    Ident odd = lid("odd" + sfx);
    Ident n = lid("n" + sfx);
    Ident m = lid("m" + sfx);
    Ident nm = lid("nm" + sfx);
    Ident mm = lid("mm" + sfx);
    Ident arg = lid("arg" + sfx);
    Bind evenBind = new Bind(localBinder(even, List.of(Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, List.of(Rep.INT))),
            new CaseE(new App(n, List.of()),
                localBinder(arg, List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
                List.of(
                    new Alt("lit", null, intLit("0"), List.of(),
                        new ghcjvm.compiler.Jstg.LitE(intLit("1"))),
                    new Alt("default", null, null, List.of(),
                        new CaseE(
                            new OpE(primop("+#"),
                                List.of(new VarArg(n), new LitArg(intLit("-1"))),
                                List.of(Rep.INT), null),
                            localBinder(nm, List.of(Rep.INT)),
                            new AltType("prim", 0, null, Rep.INT),
                            List.of(new Alt("default", null, null, List.of(),
                                new App(odd, List.of(new VarArg(nm))))))))),
            List.of(Rep.INT), false));
    Bind oddBind = new Bind(localBinder(odd, List.of(Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(m, List.of(Rep.INT))),
            new CaseE(new App(m, List.of()),
                localBinder(arg, List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
                List.of(
                    new Alt("lit", null, intLit("0"), List.of(),
                        new ghcjvm.compiler.Jstg.LitE(intLit("0"))),
                    new Alt("default", null, null, List.of(),
                        new CaseE(
                            new OpE(primop("+#"),
                                List.of(new VarArg(m), new LitArg(intLit("-1"))),
                                List.of(Rep.INT), null),
                            localBinder(mm, List.of(Rep.INT)),
                            new AltType("prim", 0, null, Rep.INT),
                            List.of(new Alt("default", null, null, List.of(),
                                new App(even, List.of(new VarArg(mm))))))))),
            List.of(Rep.INT), false));
    LetE region = new LetE(true, true, List.of(evenBind, oddBind),
        new App(even, List.of(new VarArg(lid("seed" + sfx)))));
    Ident seed = lid("seed" + sfx);
    Bind entry = fun(gid("u", module, "go" + sfx),
        List.of(localBinder(seed, List.of(Rep.INT))), List.of(Rep.INT), region);
    return docOf(module, List.of(entry), Map.of(), Map.of());
  }

  /** Three-state rotation: f0(N) answers N mod 3. */
  private static Doc threeStateDoc(String module) {
    Ident f0 = lid("f0");
    Ident f1 = lid("f1");
    Ident f2 = lid("f2");
    Ident seed = lid("seed3");
    Bind b0 = member3(f0, f1, "0", "0");
    Bind b1 = member3(f1, f2, "0", "1");
    Bind b2 = member3(f2, f0, "0", "2");
    LetE region = new LetE(true, true, List.of(b0, b1, b2),
        new App(f0, List.of(new VarArg(seed))));
    Bind entry = fun(gid("u", module, "go3"),
        List.of(localBinder(seed, List.of(Rep.INT))), List.of(Rep.INT), region);
    return docOf(module, List.of(entry), Map.of(), Map.of());
  }

  private static Bind member3(Ident self, Ident next, String zeroLit, String zeroVal) {
    Ident p = lid(self.name() + "p");
    Ident q = lid(self.name() + "q");
    Ident a = lid(self.name() + "a");
    return new Bind(localBinder(self, List.of(Rep.INT)),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(p, List.of(Rep.INT))),
            new CaseE(new App(p, List.of()),
                localBinder(a, List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
                List.of(
                    new Alt("lit", null, intLit(zeroLit), List.of(),
                        new ghcjvm.compiler.Jstg.LitE(intLit(zeroVal))),
                    new Alt("default", null, null, List.of(),
                        new CaseE(
                            new OpE(primop("+#"),
                                List.of(new VarArg(p), new LitArg(intLit("-1"))),
                                List.of(Rep.INT), null),
                            localBinder(q, List.of(Rep.INT)),
                            new AltType("prim", 0, null, Rep.INT),
                            List.of(new Alt("default", null, null, List.of(),
                                new App(next, List.of(new VarArg(q))))))))),
            List.of(Rep.INT), false));
  }

  private static void multiJoin() {
    try {
      Compiled c = compileDoc(evenOddDocLit("W12M", ""));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      boolean hasTableSwitch = false;
      MethodModel machine = null;
      for (MethodModel m : cm.methods()) {
        for (CodeElement el : codeOf(m)) {
          if (el instanceof TableSwitchInstruction) {
            hasTableSwitch = true;
            machine = m;
          }
        }
      }
      check("w12: even/odd lowers to one state-machine loop", hasTableSwitch, "none");
      if (machine != null) {
        final MethodModel mm = machine;
        boolean allocatesClosure = codeOf(mm).stream().anyMatch(el -> {
          if (el instanceof InvokeInstruction inv
              && (inv.opcode() == Opcode.INVOKESPECIAL || inv.opcode() == Opcode.INVOKESTATIC)) {
            String o = inv.method().owner().asInternalName();
            String n = inv.method().name().stringValue();
            return o.equals("ghcjvm/rts/Pap")
                || o.equals("ghcjvm/rts/Thunk")
                || (o.equals("ghcjvm/rts/Con") && n.equals("make"));
          }
          if (el instanceof java.lang.classfile.Instruction ins
              && ins.opcode() == Opcode.NEW) {
            return true;
          }
          return false;
        });
        check("w12: state machine allocates no closures", !allocatesClosure, "allocates");
      }
      Fiber e = runEntry(c, "W12M", "go", 1, List.of("int"), List.of("int"),
          new long[] {100_000L}, new Object[0]);
      check("w12: even/odd answers N = 100_000", e.w[0] == 1L, "w0=" + e.w[0]);
      Compiled c3 = compileDoc(threeStateDoc("W12T"));
      Fiber t = runEntry(c3, "W12T", "go3", 1, List.of("int"), List.of("int"),
          new long[] {100_000L}, new Object[0]);
      check("w12: 3-state machine answers N mod 3", t.w[0] == (100_000L % 3L),
          "w0=" + t.w[0]);
    } catch (Throwable t) {
      check("w12: multi-join", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 6: cross-module direct

  private static final String MOD_A = "W12A";
  private static final String MOD_B = "W12B";

  private static Ident aid(String name) {
    return gid("u", MOD_A, name);
  }

  private static Ident bid(String name) {
    return gid("u", MOD_B, name);
  }

  /** Module A: plain unboxed addition. */
  private static Doc docA() {
    Ident a = lid("xa");
    Ident b = lid("xb");
    Ident s = lid("xs");
    Bind add = fun(aid("add"),
        List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT))),
        List.of(Rep.INT),
        new CaseE(new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)),
            List.of(Rep.INT), null),
            localBinder(s, List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), new App(s, List.of())))));
    return docOf(MOD_A, List.of(add), Map.of(), Map.of());
  }

  private record TwoMods(Compiled a, Compiled b) {}

  private static TwoMods compileTwo(Doc da, Doc db) throws Exception {
    Admission admission = new Admission(Map.of(da.module(), da, db.module(), db));
    Map<String, Admission.Verdict> va = new LinkedHashMap<>();
    for (Item item : da.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(da, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused A " + b.binder().id() + ": " + v.refusal());
          }
          va.put(v.id().key(), v);
        }
      }
    }
    Map<String, Admission.Verdict> vb = new LinkedHashMap<>();
    for (Item item : db.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(db, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused B " + b.binder().id() + ": " + v.refusal());
          }
          vb.put(v.id().key(), v);
        }
      }
    }
    Compiled ca = new Compiled(new Codegen(admission, da, va), null, null);
    byte[] ba = ca.cg().compile();
    Compiled cb = new Compiled(new Codegen(admission, db, vb), null, null);
    byte[] bb = cb.cg().compile();
    return new TwoMods(new Compiled(ca.cg(), ba, new ArrayList<>(va.values())),
        new Compiled(cb.cg(), bb, new ArrayList<>(vb.values())));
  }

  private static Map<String, byte[]> filesOf(TwoMods m) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(m.a.cg().className + ".class", m.a.bytes());
    files.put(m.a.cg().className + ".link.json",
        m.a.cg().manifest(m.a.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    files.put(m.b.cg().className + ".class", m.b.bytes());
    files.put(m.b.cg().className + ".link.json",
        m.b.cg().manifest(m.b.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return files;
  }

  /** Module B entry calling A.add in non-tail position. */
  private static Doc docBGo() {
    Ident x = lid("bx");
    Ident y = lid("by");
    Ident s = lid("bs");
    Expr call = new App(aid("add"), List.of(new VarArg(x), new VarArg(y)));
    Bind go = fun(bid("go"),
        List.of(localBinder(x, List.of(Rep.INT)), localBinder(y, List.of(Rep.INT))),
        List.of(Rep.INT),
        new CaseE(call, localBinder(s, List.of(Rep.INT)),
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), new App(s, List.of())))));
    return docOf(MOD_B, List.of(go), Map.of(),
        Map.of(aid("add").key(),
            new External(aid("add"), 2, "function", "", List.of(Rep.INT, Rep.INT), false)));
  }

  /** Deep non-tail chain through the cross-module add: down(n) = n + down(n-1). */
  private static Doc docBDown() {
    Ident n = lid("dn");
    Ident nm = lid("dnm");
    Ident d = lid("dd");
    Ident s = lid("ds");
    Expr rec = new App(bid("down"), List.of(new VarArg(nm)));
    Expr inner = new CaseE(rec, localBinder(d, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(aid("add"), List.of(new VarArg(n), new VarArg(d))),
                localBinder(s, List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(), new App(s, List.of())))))));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("dnz"), List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("-1"))),
                    List.of(Rep.INT), null),
                    localBinder(nm, List.of(Rep.INT)),
                    new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(), inner))))));
    Bind down = fun(bid("down"), List.of(localBinder(n, List.of(Rep.INT))), List.of(Rep.INT), body);
    return docOf(MOD_B, List.of(down), Map.of(),
        Map.of(aid("add").key(),
            new External(aid("add"), 2, "function", "", List.of(Rep.INT, Rep.INT), false)));
  }

  private static void crossModule() {
    try {
      // Non-tail call shape pins the scalar trampoline in B's bytecode.
      TwoMods go = compileTwo(docA(), docBGo());
      check("w12: cross-module call uses invokeDirectW2",
          hasInvoke(go.b.bytes(), "ghcjvm/rts/Info", "invokeDirectW2"), "no invokeDirectW2");
      Info goInfo = new Linker(filesOf(go)).link(MOD_B, "go", 2, List.of("int", "int"),
          List.of("int"));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 40L;
      f.w[1] = 2L;
      f.next = goInfo;
      runToDone(f);
      check("w12: cross-module non-tail call is exact", f.w[0] == 42L, "w0=" + f.w[0]);
      check("w12: cross-module call leaves no depth", f.directDepth == 0,
          "depth=" + f.directDepth);

      // The callee exposes a live bound $direct handle.
      Info addInfo = new Linker(filesOf(go)).link(MOD_A, "add", 2, List.of("int", "int"),
          List.of("int"));
      java.lang.invoke.MethodHandle mh = addInfo.directEntry();
      check("w12: directEntry resolves non-null", mh != null, "null handle");
      if (mh != null) {
        Fiber df = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        int st = (int) mh.invoke(df, 40L, 2L);
        check("w12: directEntry handle invokes exactly", df.w[0] == 42L && st != Abi.FAULT,
            "w0=" + df.w[0] + " st=" + st);
        check("w12: invokeDirectW2 matches runDirect",
            addInfo.invokeDirectW2(df, 1L, 1L) != Abi.FAULT && df.w[0] == 2L,
            "w0=" + df.w[0]);
      }

      // Deep non-tail chain (depth 300) proves the INV-STACK-004/005 bounce.
      TwoMods down = compileTwo(docA(), docBDown());
      Info downInfo = new Linker(filesOf(down)).link(MOD_B, "down", 1, List.of("int"),
          List.of("int"));
      Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);
      if (!g.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + g.faultMessage());
      }
      g.pushInfo(Stop.frame(1, 0));
      g.w[0] = 300L;
      g.next = downInfo;
      runToDone(g);
      check("w12: deep cross-module chain is exact", g.w[0] == 45150L, "w0=" + g.w[0]);
      check("w12: deep chain leaves no depth", g.directDepth == 0, "depth=" + g.directDepth);

      // Mutual tail ping-pong across modules at depth 50_000.
      pingPong();
    } catch (Throwable t) {
      check("w12: cross-module", false, String.valueOf(t));
    }
  }

  private static void pingPong() throws Exception {
    Ident n = lid("pn");
    Ident nm = lid("pnm");
    Ident m = lid("pm");
    Ident mm = lid("pmm");
    // A.ping(p) = case p of 0 -> 100; _ -> B.pong(p - 1)
    Expr pingBody = new CaseE(new App(n, List.of()),
        localBinder(lid("pnz"), List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("100"))),
            new Alt("default", null, null, List.of(),
                new CaseE(new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("-1"))),
                    List.of(Rep.INT), null),
                    localBinder(nm, List.of(Rep.INT)),
                    new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(bid("pong"), List.of(new VarArg(nm)))))))));
    Doc da = docOf(MOD_A,
        List.of(fun(aid("ping"), List.of(localBinder(n, List.of(Rep.INT))), List.of(Rep.INT),
            pingBody)),
        Map.of(),
        Map.of(bid("pong").key(),
            new External(bid("pong"), 1, "function", "", List.of(Rep.INT), false)));
    // B.pong(q) = case q of 0 -> 200; _ -> A.ping(q - 1)
    Expr pongBody = new CaseE(new App(m, List.of()),
        localBinder(lid("pmz"), List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("200"))),
            new Alt("default", null, null, List.of(),
                new CaseE(new OpE(primop("+#"), List.of(new VarArg(m), new LitArg(intLit("-1"))),
                    List.of(Rep.INT), null),
                    localBinder(mm, List.of(Rep.INT)),
                    new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(aid("ping"), List.of(new VarArg(mm)))))))));
    Doc db = docOf(MOD_B,
        List.of(fun(bid("pong"), List.of(localBinder(m, List.of(Rep.INT))), List.of(Rep.INT),
            pongBody)),
        Map.of(),
        Map.of(aid("ping").key(),
            new External(aid("ping"), 1, "function", "", List.of(Rep.INT), false)));
    TwoMods pp = compileTwo(da, db);
    Map<String, byte[]> files = filesOf(pp);
    Info ping = new Linker(files).link(MOD_A, "ping", 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 50_000L;
    f.next = ping;
    runToDone(f);
    check("w12: cross-module tail ping-pong at 50_000", f.w[0] == 100L, "w0=" + f.w[0]);
  }
}
