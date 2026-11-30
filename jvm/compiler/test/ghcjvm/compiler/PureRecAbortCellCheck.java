// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * INV-QUAL-007 triad for the shared pure abort cell (see Note [Shared pure
 * abort cell] in {@code ghcjvm.rts.Fiber}).
 *
 * <p>Every eager {@code $pure} / {@code $pureRec} root call used to allocate
 * a fresh two-slot (one-slot for guarded leaves) {@code int[]} abort/step
 * cell per execution. Inside a loop that makes one strict nested worker
 * call per iteration, that is one small heap object per iteration (a
 * 17,388-candidate nested trial-division loop allocated ~417 KiB of cells
 * alone). The fiber now owns one lazily-created cell shared by every root
 * call, handed out zeroed by {@code Fiber.pureAbortCell()}.
 *
 * <p>Layout follows the INV-QUAL-007 {@code +} / {@code -} / regression
 * triad:
 *
 * <ul>
 * <li>regression: the {@code Note [Shared pure abort cell]} contract plus
 * its {@code See Note} anchors, the {@code pureAbortCell} RTS helper, the
 * {@code emitSharedAbortCell} callsite helper, and the {@code
 * MT_PURE_ABORT_CELL} descriptor; plus the emitted shape (zero {@code
 * newarray}/{@code anewarray} in a root-call caller, at least one {@code
 * Fiber.pureAbortCell} invoke). A revert to per-call allocation fails here.
 * <li>positive ({@code +}): a nested-loop program (outer counted loop with
 * an inner-kernel strict call per step) and a guarded-leaf program link
 * through the verifying {@link Linker} (the HotSpot bytecode-verifier
 * gate), evaluate identically to the native oracle, keep the abort flag
 * clear on commit, and stay within a ThreadMXBean allocation budget the
 * old shape exceeds by an order of magnitude.
 * <li>negative ({@code -}): a dirty shared cell can never leak a stale
 * abort flag or saturated step count into the next call (RTS unit leg); a
 * fuel-gate refusal still runs the eager path identically and the next
 * eligible call commits cleanly (no cross-call corruption); a zero-divisor
 * guarded leaf still records its abort in the shared cell exactly like a
 * fresh cell (the flag chain is intact; the leg asserts nothing about how
 * the eager path surfaces the fault itself).
 * </ul>
 *
 * <p>Every shape is keyed only on the eager-root-call form: no benchmark,
 * module, symbol, or literal recognition of any kind.
 */
public final class PureRecAbortCellCheck {
  private PureRecAbortCellCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionSharedCellShape();
    positiveNestedLoopParityAndAlloc();
    positiveGuardedLeafParity();
    negativeStaleCellCannotLeak();
    negativeFuelRefusalThenCommit();
    negativeGuardAbortRecorded();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("pure-abort-cell-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok pac: " + name : "FAIL pac: " + name)
        + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static OpE iop(String name, Arg a, Arg b) {
    return new OpE(primop(name), List.of(a, b), List.of(Rep.INT), null);
  }

  private static Expr intCase(Expr scrut, Expr one, Expr other) {
    Ident c = lid("k" + System.nanoTime());
    return new CaseE(scrut, lb(c, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), one),
            new Alt("default", null, null, List.of(), other)));
  }

  private static CaseE bindInt(String name, OpE op, java.util.function.Function<Ident, Expr> k) {
    Ident v = lid(name);
    return new CaseE(op, lb(v, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), k.apply(v))));
  }

  private static CaseE bindApp(String name, App app, java.util.function.Function<Ident, Expr> k) {
    Ident v = lid(name);
    return new CaseE(app, lb(v, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), k.apply(v))));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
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

  private static long countOpcode(ClassModel cm, String method, Opcode op) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof Instruction i && i.opcode() == op) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countPureAbortCell(ClassModel cm, String method) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof InvokeInstruction ii
            && ii.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && ii.method().name().stringValue().equals("pureAbortCell")) {
          n++;
        }
      }
    }
    return n;
  }

  private static List<String> callerMethods(ClassModel cm) {
    // Root callsites live in both plain blocks and $direct workers, so
    // every b-method (including $direct twins and $sdirect forwarders,
    // which simply never match the cell count) is scanned.
    List<String> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
        out.add(name);
      }
    }
    return out;
  }

  /**
   * Link through the production {@link Linker} (defining class check plus
   * the verifying loader: the HotSpot bytecode-verifier gate) and return
   * the entry {@link Info}.
   */
  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link("M", entry, arity, argReps, resultReps);
  }

  /**
   * Nested-loop module: {@code ker} is the inner trial-division kernel
   * ({@code ker d n = d*d>n ? 1 : remInt#(n,d)==0 ? 0 : ker (d+1) n}) and
   * {@code cnt} the outer counted loop ({@code cnt cand acc count target}).
   * The outer fallback makes one strict nested worker call per step, which
   * is exactly the per-iteration cell allocation the shared cell removes.
   */
  private static Doc loopDoc() {
    Ident ker = gid("ker");
    Ident cnt = gid("cnt");
    Ident d = lid("d");
    Ident n = lid("n");
    Expr kerRec = bindInt("dd", iop("*#", new VarArg(d), new VarArg(d)),
        dd -> bindInt("cc", iop(">#", new VarArg(dd), new VarArg(n)),
            cc -> intCase(new App(cc, List.of()), new LitE(intLit("1")),
                bindInt("mm", new OpE(primop("remInt#"),
                        List.of(new VarArg(n), new VarArg(d)), List.of(Rep.INT), null),
                    mm -> bindInt("c2", iop("==#", new VarArg(mm), new LitArg(intLit("0"))),
                        c2 -> intCase(new App(c2, List.of()), new LitE(intLit("0")),
                            bindInt("d1", iop("+#", new VarArg(d), new LitArg(intLit("1"))),
                                d1 -> new App(ker, List.of(new VarArg(d1), new VarArg(n))))))))));
    Bind kerBind = new Bind(tb(ker, List.of(Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, List.of(Rep.INT)), lb(n, List.of(Rep.INT))),
            kerRec, List.of(Rep.INT), false));
    Ident cand = lid("cand");
    Ident acc = lid("acc");
    Ident count = lid("count");
    Ident target = lid("target");
    Expr thenPrime = bindInt("c1", iop("+#", new VarArg(cand), new LitArg(intLit("1"))),
        c1 -> bindInt("a1", iop("+#", new VarArg(acc), new VarArg(cand)),
            a1 -> bindInt("k1", iop("+#", new VarArg(count), new LitArg(intLit("1"))),
                k1 -> new App(cnt, List.of(new VarArg(c1), new VarArg(a1),
                    new VarArg(k1), new VarArg(target))))));
    Expr elsePrime = bindInt("c2", iop("+#", new VarArg(cand), new LitArg(intLit("1"))),
        c2 -> new App(cnt, List.of(new VarArg(c2), new VarArg(acc),
            new VarArg(count), new VarArg(target))));
    Expr cntBody = bindInt("eq", iop("==#", new VarArg(count), new VarArg(target)),
        eq -> intCase(new App(eq, List.of()), new App(acc, List.of()),
            bindApp("p",
                new App(ker, List.of(new LitArg(intLit("2")), new VarArg(cand))),
                p -> intCase(new App(p, List.of()), thenPrime, elsePrime))));
    Bind cntBind = new Bind(tb(cnt, List.of(Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(cand, List.of(Rep.INT)), lb(acc, List.of(Rep.INT)),
                lb(count, List.of(Rep.INT)), lb(target, List.of(Rep.INT))),
            cntBody, List.of(Rep.INT), false));
    return new Doc("u", "M", List.of(),
        List.of(new BindGroup(true, List.of(kerBind, cntBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Guarded-leaf module: {@code q x y = remInt#(x, y)} is a non-recursive
   * leaf with a variable divisor (abort-guarded), called strictly by {@code
   * use a b = case q a b of r -> r + 1}.
   */
  private static Doc leafDoc() {
    Ident q = gid("q");
    Ident use = gid("use");
    Ident x = lid("x");
    Ident y = lid("y");
    Ident a = lid("a");
    Ident b = lid("b");
    Expr qbody = bindInt("m", iop("remInt#", new VarArg(x), new VarArg(y)),
        m -> new App(m, List.of()));
    Bind qb = new Bind(tb(q, List.of(Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(x, List.of(Rep.INT)), lb(y, List.of(Rep.INT))), qbody,
            List.of(Rep.INT), false));
    Expr ubody = bindApp("r", new App(q, List.of(new VarArg(a), new VarArg(b))),
        r -> bindInt("t", iop("+#", new VarArg(r), new LitArg(intLit("1"))),
            t -> new App(t, List.of())));
    Bind ub = new Bind(tb(use, List.of(Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(a, List.of(Rep.INT)), lb(b, List.of(Rep.INT))), ubody,
            List.of(Rep.INT), false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(qb, ub))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void regressionSharedCellShape() {
    try {
      Compiled c = compileDoc(loopDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      // The outer-loop caller is the block method invoking the inner
      // kernel worker: it must carry no array allocation at all.
      long callers = 0;
      long callersWithCell = 0;
      for (String block : callerMethods(cm)) {
        long arrays = countOpcode(cm, block, Opcode.NEWARRAY)
            + countOpcode(cm, block, Opcode.ANEWARRAY);
        long cells = countPureAbortCell(cm, block);
        if (cells > 0) {
          callers++;
          callersWithCell += cells;
          check("regression caller " + block + " allocates no arrays", arrays == 0,
              "newarray=" + arrays);
        }
      }
      check("regression one root-call caller uses the shared cell", callers >= 1,
          "callers=" + callers);
      check("regression shared cell fetched at least once", callersWithCell >= 1,
          "fetches=" + callersWithCell);
      Compiled leaf = compileDoc(leafDoc());
      ClassModel lm = ClassFile.of().parse(leaf.bytes());
      long leafCallers = 0;
      for (String block : callerMethods(lm)) {
        long arrays = countOpcode(lm, block, Opcode.NEWARRAY)
            + countOpcode(lm, block, Opcode.ANEWARRAY);
        long cells = countPureAbortCell(lm, block);
        if (cells > 0) {
          leafCallers++;
          check("regression leaf caller " + block + " allocates no arrays", arrays == 0,
              "newarray=" + arrays);
        }
      }
      check("regression guarded leaf uses the shared cell", leafCallers >= 1,
          "callers=" + leafCallers);
    } catch (Throwable t) {
      check("regression modules compile", false, t.toString());
    }
  }

  private static long runWords(Info entry, Fiber f, long[] ws) throws Exception {
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve failed: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < ws.length; i++) {
      f.w[i] = ws[i];
    }
    f.next = entry;
    int status = Abi.YIELD;
    int rounds = 0;
    while (status == Abi.YIELD && rounds < 1000000) {
      status = Dispatcher.run(f);
      rounds++;
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static long allocatedBytes() {
    com.sun.management.ThreadMXBean mx =
        (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
    return mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void positiveNestedLoopParityAndAlloc() {
    try {
      Compiled c = compileDoc(loopDoc());
      Info entry = linkEntry(c, "cnt", 4,
          List.of("int", "int", "int", "int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      long small = runWords(entry, f, new long[] {2, 0, 0, 200});
      check("positive nested loop small parity", small == 111587L, "got=" + small);
      check("positive nested loop flag clear on commit",
          f.pureAbortCell != null && f.pureAbortCell[0] == 0,
          "cell=" + Arrays.toString(f.pureAbortCell));
      // Warm up, then measure one timed run: per-iteration cells are gone,
      // so allocation must stay near the fiber/scheduler scaffolding
      // (~11 KiB measured) instead of scaling with the candidate count
      // (~428 KiB pre-fix for 2,000 targets).
      for (int i = 0; i < 2; i++) {
        runWords(entry, f, new long[] {2, 0, 0, 2000});
      }
      long before = allocatedBytes();
      long big = runWords(entry, f, new long[] {2, 0, 0, 2000});
      long delta = allocatedBytes() - before;
      check("positive nested loop big parity", big == 16274627L, "got=" + big);
      check("positive nested loop alloc budget", delta <= 65536L, "alloc=" + delta);
      check("positive nested loop flag clear after big run",
          f.pureAbortCell != null && f.pureAbortCell[0] == 0,
          "cell=" + Arrays.toString(f.pureAbortCell));
    } catch (Throwable t) {
      check("positive nested loop runs", false, t.toString());
    }
  }

  private static void positiveGuardedLeafParity() {
    try {
      Compiled c = compileDoc(leafDoc());
      Info entry = linkEntry(c, "use", 2, List.of("int", "int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      long r1 = runWords(entry, f, new long[] {10, 3});
      check("positive guarded leaf parity", r1 == 2L, "got=" + r1);
      long r2 = runWords(entry, f, new long[] {10, 4});
      check("positive guarded leaf parity two", r2 == 3L, "got=" + r2);
      check("positive guarded leaf flag clear on commit",
          f.pureAbortCell != null && f.pureAbortCell[0] == 0,
          "cell=" + Arrays.toString(f.pureAbortCell));
    } catch (Throwable t) {
      check("positive guarded leaf runs", false, t.toString());
    }
  }

  private static void negativeStaleCellCannotLeak() {
    // RTS unit leg: dirty the shared cell, then re-fetch. The helper must
    // hand back the SAME array with both slots cleared, so a set abort
    // flag or a saturated step count can never leak into the next call.
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    check("negative fresh fiber starts cell-free", f.pureAbortCell == null,
        "cell=" + Arrays.toString(f.pureAbortCell));
    int[] first = f.pureAbortCell();
    check("negative first fetch creates a two-slot cell",
        first != null && first.length == 2 && first[0] == 0 && first[1] == 0,
        "cell=" + Arrays.toString(first));
    first[0] = 1;
    first[1] = Integer.MAX_VALUE;
    int[] second = f.pureAbortCell();
    check("negative refetch reuses the same cell", second == first,
        "same=" + (second == first));
    check("negative refetch clears a stale abort flag", second[0] == 0,
        "flag=" + second[0]);
    check("negative refetch clears saturated steps", second[1] == 0,
        "steps=" + second[1]);
  }

  private static void negativeFuelRefusalThenCommit() {
    // A fiber below the worker fuel minimum must take the eager path with
    // identical results (the cell is not even fetched on refusal), and the
    // next eligible call on the same fiber must commit cleanly: the shared
    // cell carries no refusal residue.
    try {
      Compiled c = compileDoc(loopDoc());
      Info entry = linkEntry(c, "cnt", 4,
          List.of("int", "int", "int", "int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber thin = new Fiber(1L, 1 << 20, false);
      long refused = runWords(entry, thin, new long[] {2, 0, 0, 200});
      check("negative fuel refusal keeps parity", refused == 111587L, "got=" + refused);
      Fiber full = sched.newFiber(0);
      long committed = runWords(entry, full, new long[] {2, 0, 0, 200});
      check("negative next eligible call commits parity", committed == 111587L,
          "got=" + committed);
      check("negative next eligible call flag clear",
          full.pureAbortCell != null && full.pureAbortCell[0] == 0,
          "cell=" + Arrays.toString(full.pureAbortCell));
    } catch (Throwable t) {
      check("negative fuel refusal runs", false, t.toString());
    }
  }

  private static void negativeGuardAbortRecorded() {
    // A zero-divisor guarded leaf must still record its abort in the shared
    // cell exactly like a fresh cell: the worker sets slot 0 and the
    // caller diverts. The leg asserts only the flag chain (set on the
    // bailing call, clear on the next committing call with identical
    // parity), never how the eager path itself surfaces the fault.
    try {
      Compiled c = compileDoc(leafDoc());
      Info entry = linkEntry(c, "use", 2, List.of("int", "int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      boolean diverted = false;
      try {
        runWords(entry, f, new long[] {10, 0});
      } catch (Throwable expected) {
        diverted = true;
      }
      check("negative zero divisor never commits", diverted, "committed?!");
      check("negative zero divisor records abort flag",
          f.pureAbortCell != null && f.pureAbortCell[0] == 1,
          "cell=" + Arrays.toString(f.pureAbortCell));
      long after = runWords(entry, f, new long[] {10, 4});
      check("negative post-abort call commits parity", after == 3L, "got=" + after);
      check("negative post-abort call flag clear",
          f.pureAbortCell != null && f.pureAbortCell[0] == 0,
          "cell=" + Arrays.toString(f.pureAbortCell));
    } catch (Throwable t) {
      check("negative guard abort runs", false, t.toString());
    }
  }
}
