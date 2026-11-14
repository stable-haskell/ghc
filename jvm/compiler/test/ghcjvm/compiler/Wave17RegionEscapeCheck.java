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
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AllocationCounterOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 17-2 check (TODO line 67): JSTG region escape analysis and
 * constructor/closure virtualization ({@link RegionEscapeLowering}).
 *
 * <ul>
 *   <li>Test 1: a multi-predecessor join loop (&gt;300 bytes of bytecode,
 *   far past HotSpot C2 {@code MaxBCEAEstimateSize = 150}) carrying
 *   {@code Maybe Int#} state across an entry plus three backedges,
 *   scrutinized every iteration for 1,000,000 iterations, with a saturated
 *   local helper inlined into the loop. Exact result parity with the
 *   feature off; zero {@code Con} allocations in the whole class with it
 *   on; dramatic allocation drop and reported warm ns/op speedup.</li>
 *   <li>Test 2: partial escape sunk to the cold exit: a per-iteration
 *   {@code (,) a b} that is scrutinized hot but returned only at
 *   {@code i == N}. The returned {@code Con} carries the exact
 *   {@code Info}/tag/fields, the Haskell allocation charge is exactly one
 *   constructor charge with the feature on ({@code N} charges with it
 *   off).</li>
 *   <li>Test 3: {@code INV-STACK-003} under fuel-yield suspension: an
 *   {@code Either Int# Word#} loop with tiny fuel forces many
 *   {@code YIELD}s with live virtualized state; every resume is exact.</li>
 *   <li>Unit level: {@code VIRTUAL}/{@code SINKABLE}/{@code ESCAPING}
 *   classification plus the {@code -Dghcjvm.regionEscape=false}
 *   kill-switch.</li>
 * </ul>
 */
public final class Wave17RegionEscapeCheck {
  private Wave17RegionEscapeCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  public static int run() {
    FAILURES.clear();
    try {
      classify();
    } catch (Throwable t) {
      check("w17: classify runs", false, String.valueOf(t));
    }
    try {
      multiJoinMaybe();
    } catch (Throwable t) {
      check("w17: multi-join loop runs", false, String.valueOf(t));
    }
    try {
      sinkPair();
    } catch (Throwable t) {
      check("w17: sink runs", false, String.valueOf(t));
    }
    try {
      eitherYield();
    } catch (Throwable t) {
      check("w17: yield runs", false, String.valueOf(t));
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

  private static Lit wordLit(String value) {
    return new Lit("number", "word", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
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

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w17: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w17: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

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

  private static Fiber exec(Info info, List<String> resultReps, long fuel, long... words)
      throws Exception {
    Fiber f = new Fiber(fuel, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int k = 0; k < words.length; k++) {
      f.w[k] = words[k];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  private static Fiber execYield(Info info, List<String> resultReps, long fuel, int[] yields,
      long... words) throws Exception {
    Fiber f = new Fiber(fuel, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int k = 0; k < words.length; k++) {
      f.w[k] = words[k];
    }
    f.next = info;
    yields[0] = runToDone(f);
    return f;
  }

  private static long allocatedBytes(Runnable body) {
    com.sun.management.ThreadMXBean bean =
        (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory
            .getThreadMXBean();
    if (!bean.isThreadAllocatedMemorySupported()) {
      return -1L;
    }
    long id = Thread.currentThread().threadId();
    long before = bean.getThreadAllocatedBytes(id);
    body.run();
    return bean.getThreadAllocatedBytes(id) - before;
  }

  /** Primitive-case padding: nested pure arithmetic over live vars. */
  private static Expr pad(Expr inner, String tag, List<Ident> vars, int depth) {
    Expr e = inner;
    for (int d = depth - 1; d >= 0; d--) {
      Ident a = vars.get(d % vars.size());
      Ident b = vars.get((d + 1) % vars.size());
      Ident r = lid("w17pad" + tag + "_" + d);
      e = new CaseE(
          new OpE(primop(d % 2 == 0 ? "+#" : "*#"), List.of(new VarArg(a), new VarArg(b)), INT,
              null),
          localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), e)));
    }
    return e;
  }

  // ------------------------------------------------------- classfile inspection

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  /**
   * Count heap {@code Con} materializations in the whole class. One
   * allocation site emits one {@code new}; the following
   * {@code invokespecial} belongs to the same site, so only {@code new} is
   * counted.
   */
  private static int conAllocs(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof NewObjectInstruction ni
            && ni.className().asInternalName().startsWith("ghcjvm/rts/Con$")) {
          n++;
        } else if (el instanceof InvokeInstruction inv) {
          String owner = inv.method().owner().asInternalName();
          String name = inv.method().name().stringValue();
          if (owner.equals("ghcjvm/rts/Con")
              && (name.equals("boxInt") || name.equals("boxChar"))) {
            n++;
          }
        }
      }
    }
    return n;
  }

  /** Per-method inventory: name, code bytes, fuel-poll and goto presence. */
  private static String methodInventory(byte[] bytes) throws Exception {
    StringBuilder sb = new StringBuilder();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      long size = 0;
      boolean fuel = false;
      boolean go = false;
      for (CodeElement el : codeOf(m)) {
        if (el instanceof Instruction ins) {
          size += ins.sizeInBytes();
          if (ins.opcode() == java.lang.classfile.Opcode.GOTO) {
            go = true;
          }
          if (el instanceof java.lang.classfile.instruction.FieldInstruction fi
              && fi.opcode() == java.lang.classfile.Opcode.GETFIELD
              && fi.field().name().stringValue().equals("fuel")) {
            fuel = true;
          }
        }
      }
      sb.append("    ").append(m.methodName().stringValue()).append(" bytes=").append(size)
          .append(" fuel=").append(fuel).append(" goto=").append(go).append('\n');
    }
    return sb.toString();
  }

  /** Largest method body in bytes (sum of instruction sizes). */
  private static long maxMethodBytes(byte[] bytes) throws Exception {
    long best = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      long size = 0;
      for (CodeElement el : codeOf(m)) {
        if (el instanceof Instruction ins) {
          size += ins.sizeInBytes();
        }
      }
      best = Math.max(best, size);
    }
    return best;
  }

  // ------------------------------------------------------------- constructors

  private static Map<String, Constructor> maybeCtors(String module) {
    Ident nothing = conIdent("u", module, "W17Nothing");
    Ident just = conIdent("u", module, "W17Just");
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(nothing.key(), new Constructor(nothing, null, 1, 0, List.of(), null));
    out.put(just.key(), new Constructor(just, null, 2, 1, List.of(Rep.INT), null));
    return out;
  }

  private static Map<String, Constructor> pairCtors(String module) {
    Ident pair = conIdent("u", module, "W17Pair");
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(pair.key(), new Constructor(pair, null, 1, 2, List.of(Rep.INT, Rep.INT), null));
    return out;
  }

  private static Map<String, Constructor> eitherCtors(String module) {
    Ident left = conIdent("u", module, "W17Left");
    Ident right = conIdent("u", module, "W17Right");
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(left.key(), new Constructor(left, null, 1, 1, List.of(Rep.INT), null));
    out.put(right.key(), new Constructor(right, null, 2, 1, List.of(Rep.WORD), null));
    return out;
  }

  // ------------------------------------------------- classify unit coverage

  private static void classify() {
    Map<String, Constructor> ctors = maybeCtors("W17U");
    Ident just = conIdent("u", "W17U", "W17Just");
    Ident nothing = conIdent("u", "W17U", "W17Nothing");
    Ident x = lid("ux");
    Ident v = lid("uv");
    Ident w = lid("uw");
    Ident c = lid("uc");
    Ident f = lid("uf");
    RegionEscapeLowering.Stats z = RegionEscapeLowering.drainStats();
    check("w17: stats start at zero",
        z.foldedLets() == 0 && z.sunkLets() == 0 && z.scalarizedJoins() == 0
            && z.inlinedClosures() == 0,
        String.valueOf(z));
    // VIRTUAL: every use is a matching case scrutiny.
    Bind virt = new Bind(localBinder(x, LIFTED),
        new ConRhs("none", just, List.of(new VarArg(v)), List.of()));
    Expr virtBody = new CaseE(new App(x, List.of()), localBinder(lid("uwild"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", just, null, List.of(localBinder(w, INT)), new App(w, List.of())),
            new Alt("data", nothing, null, List.of(),
                new LitE(intLit("0")))));
    RegionEscapeLowering.Decision dVirt =
        RegionEscapeLowering.classifyLetCon(virt, List.of(), virtBody, ctors);
    check("w17: case-only binding is VIRTUAL",
        dVirt.outcome() == RegionEscapeLowering.Outcome.VIRTUAL, String.valueOf(dVirt));
    // SINKABLE: scrutinized hot, one cold whole-value escape.
    Expr sinkBody = new CaseE(new App(c, List.of()), localBinder(lid("ucb"), INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(x, List.of())),
            new Alt("default", null, null, List.of(), virtBody)));
    RegionEscapeLowering.Decision dSink =
        RegionEscapeLowering.classifyLetCon(virt, List.of(), sinkBody, ctors);
    check("w17: single cold escape is SINKABLE",
        dSink.outcome() == RegionEscapeLowering.Outcome.SINKABLE, String.valueOf(dSink));
    // ESCAPING: passed as a call argument (heap field / unknown call).
    Expr escBody = new App(f, List.of(new VarArg(x)));
    RegionEscapeLowering.Decision dEsc =
        RegionEscapeLowering.classifyLetCon(virt, List.of(), escBody, ctors);
    check("w17: call-argument use is ESCAPING",
        dEsc.outcome() == RegionEscapeLowering.Outcome.ESCAPING, String.valueOf(dEsc));
    // ESCAPING: two whole-value returns.
    Expr escBody2 = new CaseE(new App(c, List.of()), localBinder(lid("ucb2"), INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(x, List.of())),
            new Alt("default", null, null, List.of(), new App(x, List.of()))));
    RegionEscapeLowering.Decision dEsc2 =
        RegionEscapeLowering.classifyLetCon(virt, List.of(), escBody2, ctors);
    check("w17: double escape is ESCAPING",
        dEsc2.outcome() == RegionEscapeLowering.Outcome.ESCAPING, String.valueOf(dEsc2));
    // Kill-switch: disabled rewriting returns the identical tree.
    String prev = System.getProperty("ghcjvm.regionEscape");
    System.setProperty("ghcjvm.regionEscape", "false");
    try {
      LetE sample = new LetE(false, false, List.of(virt), virtBody);
      check("w17: kill-switch returns input unchanged",
          RegionEscapeLowering.rewriteLet(sample, ctors, Set.of()) == sample, "");
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.regionEscape");
      } else {
        System.setProperty("ghcjvm.regionEscape", prev);
      }
    }
  }

  // ------------------------------------------------- test 1: multi-join loop

  private static final long LOOP_N = 1_000_000L;

  private static long oracleLoop(long n) {
    boolean isJust = true;
    long sv = 0;
    long i = 0;
    long acc = 0;
    while (true) {
      if (isJust) {
        long v = sv;
        if (i >= n) {
          return acc + v;
        }
        long accv = acc + v;
        long i1 = i + 1;
        if ((i & 1) == 0) {
          isJust = false;
          i = i1;
          acc = accv;
        } else {
          isJust = true;
          sv = v + 1;
          i = i1;
          acc = accv;
        }
      } else {
        if (i >= n) {
          return acc;
        }
        isJust = true;
        sv = i + 10;
        i = i + 1;
      }
    }
  }

  private static Doc loopDoc(String module) {
    Map<String, Constructor> ctors = maybeCtors(module);
    Ident just = conIdent("u", module, "W17Just");
    Ident nothing = conIdent("u", module, "W17Nothing");
    Ident main = gid("u", module, "w17loop");
    Ident j = lid("w17j");
    Ident s = lid("w17s");
    Ident i = lid("w17i");
    Ident acc = lid("w17acc");
    Ident wild = lid("w17wild");
    Ident v = lid("w17v");
    Ident t1 = lid("w17t1");
    Ident t2 = lid("w17t2");
    Ident t3 = lid("w17t3");
    Ident accv = lid("w17accv");
    Ident i1 = lid("w17i1");
    Ident v2 = lid("w17v2");
    Ident v0 = lid("w17v0");
    Ident i1n = lid("w17i1n");
    Ident bump = lid("w17bump");
    Ident d = lid("w17d");
    Ident nn = lid("w17n");
    Ident s0 = lid("w17s0");
    Ident sn = lid("w17sn");
    Ident sj = lid("w17sj");
    Ident sj0 = lid("w17sj0");
    VarArg nArg = new VarArg(nn);
    // Saturated local helper: inlined into both loop branches when enabled.
    Bind bumpBind = new Bind(localBinder(bump, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(d, INT)),
            new OpE(primop("+#"), List.of(new VarArg(d), new LitArg(intLit("1"))), INT, null),
            INT, false));
    // Just branch: exit or continue with Nothing/Just (two backedges).
    Expr toNothing = new LetE(false, false,
        List.of(new Bind(localBinder(sn, LIFTED),
            new ConRhs("none", nothing, List.of(), List.of()))),
        new App(j, List.of(new VarArg(sn), new VarArg(i1), new VarArg(accv))));
    Expr toJust = new CaseE(new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(intLit("1"))),
        INT, null), localBinder(v2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            pad(new LetE(false, false,
                List.of(new Bind(localBinder(sj, LIFTED),
                    new ConRhs("none", just, List.of(new VarArg(v2)), List.of()))),
                new App(j, List.of(new VarArg(sj), new VarArg(i1), new VarArg(accv)))),
                "B", List.of(v2, i1, accv), 6))));
    Expr justCont = new CaseE(new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(v)), INT,
        null), localBinder(accv, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(bump, List.of(new VarArg(i))), localBinder(i1, INT),
                new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    pad(new CaseE(
                        new OpE(primop("andI#"),
                            List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
                        localBinder(t2, INT), new AltType("prim", 0, null, Rep.INT),
                        List.of(new Alt("lit", null, intLit("0"), List.of(), toNothing),
                            new Alt("default", null, null, List.of(), toJust))),
                        "A", List.of(i, acc, v), 6)))))));
    Expr justBranch = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), nArg), INT, null),
        localBinder(t1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(v)), INT, null)),
            new Alt("default", null, null, List.of(), justCont)));
    // Nothing branch: exit or reset to Just (third backedge).
    Expr nothingCont = new CaseE(new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(
        intLit("10"))), INT, null), localBinder(v0, INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            pad(new CaseE(new App(bump, List.of(new VarArg(i))), localBinder(i1n, INT),
                new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new LetE(false, false,
                        List.of(new Bind(localBinder(sj0, LIFTED),
                            new ConRhs("none", just, List.of(new VarArg(v0)), List.of()))),
                        new App(j, List.of(new VarArg(sj0), new VarArg(i1n),
                            new VarArg(acc))))))),
                "C", List.of(i, acc, v0), 6))));
    Expr nothingBranch = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), nArg), INT, null),
        localBinder(t3, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), nothingCont)));
    Expr jBody = new LetE(false, false, List.of(bumpBind),
        new CaseE(new App(s, List.of()), localBinder(wild, LIFTED),
            new AltType("alg", 0, null, null),
            List.of(
                new Alt("data", just, null, List.of(localBinder(v, INT)), justBranch),
                new Alt("data", nothing, null, List.of(), nothingBranch))));
    Bind jBind = new Bind(localBinder(j, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(s, LIFTED), localBinder(i, INT), localBinder(acc, INT)),
            jBody, INT, false));
    Expr entry = new LetE(false, false,
        List.of(new Bind(localBinder(s0, LIFTED),
            new ConRhs("none", just, List.of(new LitArg(intLit("0"))), List.of()))),
        new App(j, List.of(new VarArg(s0), new LitArg(intLit("0")), new LitArg(intLit("0")))));
    Bind entryBind = fun(main, List.of(localBinder(nn, INT)), INT,
        new LetE(true, true, List.of(jBind), entry));
    return docOf(module, List.of(entryBind), false, ctors);
  }

  private static void multiJoinMaybe() throws Exception {
    long oracle = oracleLoop(LOOP_N);
    check("w17: oracle pins loop(1000000)", oracle == 250005000000L, "oracle=" + oracle);
    String prev = System.getProperty("ghcjvm.regionEscape");
    Compiled opt;
    RegionEscapeLowering.Stats optStats;
    try {
      System.setProperty("ghcjvm.regionEscape", "true");
      RegionEscapeLowering.drainStats();
      opt = compileDoc(loopDoc("W17A"));
      optStats = RegionEscapeLowering.drainStats();
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.regionEscape");
      } else {
        System.setProperty("ghcjvm.regionEscape", prev);
      }
    }
    checkLoader(opt, "loop optimized");
    Compiled base;
    RegionEscapeLowering.Stats baseStats;
    try {
      System.setProperty("ghcjvm.regionEscape", "false");
      RegionEscapeLowering.drainStats();
      base = compileDoc(loopDoc("W17B"));
      baseStats = RegionEscapeLowering.drainStats();
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.regionEscape");
      } else {
        System.setProperty("ghcjvm.regionEscape", prev);
      }
    }
    checkLoader(base, "loop baseline");
    check("w17: disabled mode performs no rewrites",
        baseStats.foldedLets() == 0 && baseStats.sunkLets() == 0
            && baseStats.scalarizedJoins() == 0 && baseStats.foldedConCases() == 0
            && baseStats.inlinedClosures() == 0,
        String.valueOf(baseStats));
    check("w17: loop scalarizes the join", optStats.scalarizedJoins() >= 1,
        String.valueOf(optStats));
    check("w17: loop folds constructor lets", optStats.foldedLets() >= 3,
        String.valueOf(optStats));
    check("w17: loop inlines the local helper", optStats.inlinedClosures() >= 1,
        String.valueOf(optStats));
    int optAllocs = conAllocs(opt.bytes());
    int baseAllocs = conAllocs(base.bytes());
    check("w17: optimized loop allocates no Con", optAllocs == 0, "allocs=" + optAllocs);
    check("w17: baseline loop allocates Con", baseAllocs >= 1, "allocs=" + baseAllocs);
    long optBytes = maxMethodBytes(opt.bytes());
    long baseBytes = maxMethodBytes(base.bytes());
    System.out.println("w17: loop max method bytes opt=" + optBytes + " base=" + baseBytes);
    check("w17: optimized method exceeds 300B", optBytes > 300, "bytes=" + optBytes);
    check("w17: baseline method exceeds 300B", baseBytes > 300, "bytes=" + baseBytes);
    Info optInfo = linkEntry(opt, "W17A", "w17loop", 1, List.of("int"), List.of("int"));
    Info baseInfo = linkEntry(base, "W17B", "w17loop", 1, List.of("int"), List.of("int"));
    for (int k = 0; k < 3; k++) {
      exec(optInfo, List.of("int"), 1L << 32, LOOP_N);
      exec(baseInfo, List.of("int"), 1L << 32, LOOP_N);
    }
    Fiber fo = exec(optInfo, List.of("int"), 1L << 32, LOOP_N);
    Fiber fb = exec(baseInfo, List.of("int"), 1L << 32, LOOP_N);
    check("w17: optimized loop is exact", fo.w[0] == oracle, "w0=" + fo.w[0]);
    check("w17: baseline loop is exact", fb.w[0] == oracle, "w0=" + fb.w[0]);
    long baseAlloc = allocatedBytes(() -> {
      try {
        exec(baseInfo, List.of("int"), 1L << 32, LOOP_N);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
    });
    long optAlloc = allocatedBytes(() -> {
      try {
        exec(optInfo, List.of("int"), 1L << 32, LOOP_N);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
    });
    System.out.println("w17: loop thread bytes opt=" + optAlloc + " base=" + baseAlloc);
    check("w17: near-zero inner-loop bytes",
        baseAlloc > 0 && optAlloc >= 0 && optAlloc * 50 <= baseAlloc,
        "opt=" + optAlloc + " base=" + baseAlloc);
    for (int k = 0; k < 5; k++) {
      exec(optInfo, List.of("int"), 1L << 32, LOOP_N);
      exec(baseInfo, List.of("int"), 1L << 32, LOOP_N);
    }
    int runs = 7;
    long t0 = System.nanoTime();
    for (int k = 0; k < runs; k++) {
      exec(optInfo, List.of("int"), 1L << 32, LOOP_N);
    }
    long t1 = System.nanoTime();
    for (int k = 0; k < runs; k++) {
      exec(baseInfo, List.of("int"), 1L << 32, LOOP_N);
    }
    long t2 = System.nanoTime();
    double optNs = (t1 - t0) / (double) runs / LOOP_N;
    double baseNs = (t2 - t1) / (double) runs / LOOP_N;
    System.out.println(
        "w17: loop ns/op opt=" + optNs + " base=" + baseNs + " speedup=" + (baseNs / optNs));
  }

  // ------------------------------------------------- test 2: sink to exit

  private static final long PAIR_N = 200_000L;

  private static Doc pairDoc(String module) {
    Map<String, Constructor> ctors = pairCtors(module);
    Ident pair = conIdent("u", module, "W17Pair");
    Ident main = gid("u", module, "w17pair");
    Ident go = lid("w17go");
    Ident a = lid("w17a");
    Ident b = lid("w17b");
    Ident i = lid("w17i");
    Ident p = lid("w17p");
    Ident wild = lid("w17wild");
    Ident t = lid("w17t");
    Ident x = lid("w17x");
    Ident y = lid("w17y");
    Ident a1 = lid("w17a1");
    Ident b1 = lid("w17b1");
    Ident i1 = lid("w17i1");
    Ident pn = lid("w17pn");
    Expr step = new CaseE(new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))),
        INT, null), localBinder(a1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(y), new LitArg(intLit("2"))), INT,
                    null),
                localBinder(b1, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))),
                            INT, null),
                        localBinder(i1, INT), new AltType("prim", 0, null, Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new App(go, List.of(new VarArg(a1), new VarArg(b1),
                                new VarArg(i1))))))))))));
    Expr goBody = new LetE(false, false,
        List.of(new Bind(localBinder(p, LIFTED),
            new ConRhs("none", pair, List.of(new VarArg(a), new VarArg(b)), List.of()))),
        new CaseE(new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(pn)), INT, null),
            localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("lit", null, intLit("1"), List.of(), new App(p, List.of())),
                new Alt("default", null, null, List.of(),
                    new CaseE(new App(p, List.of()), localBinder(wild, LIFTED),
                        new AltType("alg", 0, null, null),
                        List.of(new Alt("data", pair, null,
                            List.of(localBinder(x, INT), localBinder(y, INT)), step)))))));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(a, INT), localBinder(b, INT), localBinder(i, INT)), goBody, INT,
            false));
    Bind entryBind = fun(main, List.of(localBinder(pn, INT)), LIFTED,
        new LetE(true, true, List.of(goBind), new App(go,
            List.of(new LitArg(intLit("0")), new LitArg(intLit("0")), new LitArg(intLit("0"))))));
    return docOf(module, List.of(entryBind), false, ctors);
  }

  private static void sinkPair() throws Exception {
    long pairCharge = Codegen.constructorChargeBytes(List.of(Rep.INT, Rep.INT));
    String prev = System.getProperty("ghcjvm.regionEscape");
    Compiled opt;
    RegionEscapeLowering.Stats optStats;
    try {
      System.setProperty("ghcjvm.regionEscape", "true");
      RegionEscapeLowering.drainStats();
      opt = compileDoc(pairDoc("W17C"));
      optStats = RegionEscapeLowering.drainStats();
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.regionEscape");
      } else {
        System.setProperty("ghcjvm.regionEscape", prev);
      }
    }
    checkLoader(opt, "pair optimized");
    Compiled base;
    try {
      System.setProperty("ghcjvm.regionEscape", "false");
      base = compileDoc(pairDoc("W17D"));
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.regionEscape");
      } else {
        System.setProperty("ghcjvm.regionEscape", prev);
      }
    }
    checkLoader(base, "pair baseline");
    check("w17: pair sinks one cold escape", optStats.sunkLets() >= 1,
        String.valueOf(optStats));
    Info optInfo = linkEntry(opt, "W17C", "w17pair", 1, List.of("int"), List.of("lifted"));
    Info baseInfo = linkEntry(base, "W17D", "w17pair", 1, List.of("int"), List.of("lifted"));
    exec(optInfo, List.of("lifted"), 1L << 32, PAIR_N);
    exec(baseInfo, List.of("lifted"), 1L << 32, PAIR_N);
    Fiber fo = exec(optInfo, List.of("lifted"), 1L << 32, PAIR_N);
    Fiber fb = exec(baseInfo, List.of("lifted"), 1L << 32, PAIR_N);
    check("w17: optimized pair returns a Con", fo.r[0] instanceof Con,
        String.valueOf(fo.r[0]));
    check("w17: baseline pair returns a Con", fb.r[0] instanceof Con, String.valueOf(fb.r[0]));
    Con co = (Con) fo.r[0];
    Con cb = (Con) fb.r[0];
    check("w17: optimized pair has tag 1", co.tag() == 1, "tag=" + co.tag());
    check("w17: optimized pair shape is W2", co.getClass().getSimpleName().equals("W2"),
        co.getClass().getName());
    check("w17: optimized pair fields are exact",
        co.wordCount() == 2 && co.word(0) == PAIR_N && co.word(1) == 2 * PAIR_N,
        "w0=" + co.word(0) + " w1=" + co.word(1));
    check("w17: baseline pair fields are exact",
        cb.wordCount() == 2 && cb.word(0) == PAIR_N && cb.word(1) == 2 * PAIR_N,
        "w0=" + cb.word(0) + " w1=" + cb.word(1));
    long optCharged = -AllocationCounterOps.readCurrent(fo);
    long baseCharged = -AllocationCounterOps.readCurrent(fb);
    System.out.println(
        "w17: pair Haskell bytes opt=" + optCharged + " base=" + baseCharged + " one="
            + pairCharge);
    check("w17: optimized pair charges exactly once", optCharged == pairCharge,
        "charged=" + optCharged + " one=" + pairCharge);
    // The exit iteration constructs the pair before taking the exit branch,
    // so the baseline allocates (and charges) once per loop iteration plus
    // the final exit construction.
    check("w17: baseline pair charges per iteration",
        baseCharged == pairCharge * (PAIR_N + 1),
        "charged=" + baseCharged + " expected=" + (pairCharge * (PAIR_N + 1)));
    long baseAlloc = allocatedBytes(() -> {
      try {
        exec(baseInfo, List.of("lifted"), 1L << 32, PAIR_N);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
    });
    long optAlloc = allocatedBytes(() -> {
      try {
        exec(optInfo, List.of("lifted"), 1L << 32, PAIR_N);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
    });
    System.out.println("w17: pair thread bytes opt=" + optAlloc + " base=" + baseAlloc);
    check("w17: sunk escape allocates once",
        baseAlloc > 0 && optAlloc >= 0 && optAlloc * 50 <= baseAlloc,
        "opt=" + optAlloc + " base=" + baseAlloc);
    // The sunk site is singular: sinking never clones materializations.
    int optSites = conAllocs(opt.bytes());
    check("w17: sunk pair has one materialization site", optSites == 1, "sites=" + optSites);
  }

  // ------------------------------------------------- test 3: yield safety

  private static final long EITHER_N = 50_000L;
  private static final long EITHER_FUEL = 2_000L;

  private static long oracleEither(long n) {
    boolean isLeft = true;
    long lv = 0;
    long wv = 0;
    long i = 0;
    long acc = 0;
    while (true) {
      if (isLeft) {
        long v = lv;
        if (i >= n) {
          return acc + v;
        }
        isLeft = false;
        wv = v + 1;
        i++;
        acc += v;
      } else {
        long vl = wv + i;
        isLeft = true;
        lv = vl;
        i++;
        acc++;
      }
    }
  }

  private static Doc eitherDoc(String module) {
    Map<String, Constructor> ctors = eitherCtors(module);
    Ident left = conIdent("u", module, "W17Left");
    Ident right = conIdent("u", module, "W17Right");
    Ident main = gid("u", module, "w17either");
    Ident go = lid("w17ego");
    Ident e = lid("w17e");
    Ident i = lid("w17ei");
    Ident acc = lid("w17eacc");
    Ident wild = lid("w17ewild");
    Ident v = lid("w17ev");
    Ident t = lid("w17et");
    Ident v1 = lid("w17ev1");
    Ident w = lid("w17ew");
    Ident er = lid("w17eer");
    Ident i1 = lid("w17ei1");
    Ident accv = lid("w17eaccv");
    Ident v2 = lid("w17ev2");
    Ident vl = lid("w17evl");
    Ident el = lid("w17eel");
    Ident i1r = lid("w17ei1r");
    Ident acc1 = lid("w17eacc1");
    Ident e0 = lid("w17ee0");
    Ident en = lid("w17en");
    Expr leftCont = new CaseE(new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(
        intLit("1"))), INT, null), localBinder(v1, INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new OpE(primop("int2Word#"), List.of(new VarArg(v1)), WORD, null),
                localBinder(w, WORD), new AltType("prim", 0, null, Rep.WORD),
                List.of(new Alt("default", null, null, List.of(),
                    new LetE(false, false,
                        List.of(new Bind(localBinder(er, LIFTED),
                            new ConRhs("none", right, List.of(new VarArg(w)), List.of()))),
                        new CaseE(
                            new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(
                                intLit("1"))), INT, null),
                            localBinder(i1, INT), new AltType("prim", 0, null, Rep.INT),
                            List.of(new Alt("default", null, null, List.of(),
                                new CaseE(
                                    new OpE(primop("+#"),
                                        List.of(new VarArg(acc), new VarArg(v)), INT, null),
                                    localBinder(accv, INT),
                                    new AltType("prim", 0, null, Rep.INT),
                                    List.of(new Alt("default", null, null, List.of(),
                                        new App(go, List.of(new VarArg(er), new VarArg(i1),
                                            new VarArg(accv))))))))))))))));
    Expr leftBranch = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(en)), INT, null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(v)), INT, null)),
            new Alt("default", null, null, List.of(),
                pad(leftCont, "E1", List.of(v, i, acc), 6))));
    Expr rightTail = new LetE(false, false,
        List.of(new Bind(localBinder(el, LIFTED),
            new ConRhs("none", left, List.of(new VarArg(vl)), List.of()))),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(
                intLit("1"))), INT, null),
            localBinder(i1r, INT), new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("+#"),
                        List.of(new VarArg(acc), new LitArg(intLit("1"))),
                        INT, null),
                    localBinder(acc1, INT),
                    new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(go, List.of(new VarArg(el), new VarArg(i1r),
                            new VarArg(acc1))))))))));
    Expr rightBranch = new CaseE(new OpE(primop("word2Int#"), List.of(new VarArg(w)), INT, null),
        localBinder(v2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(v2), new VarArg(i)), INT, null),
                localBinder(vl, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    pad(rightTail, "E2", List.of(vl, i, acc), 6)))))));
    Expr goBody = new CaseE(new App(e, List.of()), localBinder(wild, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", left, null, List.of(localBinder(v, INT)), leftBranch),
            new Alt("data", right, null, List.of(localBinder(w, WORD)), rightBranch)));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(e, LIFTED), localBinder(i, INT), localBinder(acc, INT)), goBody,
            INT, false));
    Expr entry = new LetE(false, false,
        List.of(new Bind(localBinder(e0, LIFTED),
            new ConRhs("none", left, List.of(new LitArg(intLit("0"))), List.of()))),
        new App(go, List.of(new VarArg(e0), new LitArg(intLit("0")), new LitArg(intLit("0")))));
    Bind entryBind = fun(main, List.of(localBinder(en, INT)), INT,
        new LetE(true, true, List.of(goBind), entry));
    return docOf(module, List.of(entryBind), false, ctors);
  }

  private static void eitherYield() throws Exception {
    long oracle = oracleEither(EITHER_N);
    String prev = System.getProperty("ghcjvm.regionEscape");
    Compiled opt;
    RegionEscapeLowering.Stats optStats;
    try {
      System.setProperty("ghcjvm.regionEscape", "true");
      RegionEscapeLowering.drainStats();
      opt = compileDoc(eitherDoc("W17E"));
      optStats = RegionEscapeLowering.drainStats();
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.regionEscape");
      } else {
        System.setProperty("ghcjvm.regionEscape", prev);
      }
    }
    checkLoader(opt, "either optimized");
    Compiled base;
    try {
      System.setProperty("ghcjvm.regionEscape", "false");
      base = compileDoc(eitherDoc("W17F"));
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.regionEscape");
      } else {
        System.setProperty("ghcjvm.regionEscape", prev);
      }
    }
    checkLoader(base, "either baseline");
    check("w17: either scalarizes the join", optStats.scalarizedJoins() >= 1,
        String.valueOf(optStats));
    check("w17: optimized either allocates no Con", conAllocs(opt.bytes()) == 0,
        "allocs=" + conAllocs(opt.bytes()));
    System.out.println("w17: either opt methods:\n" + methodInventory(opt.bytes()));
    System.out.println("w17: either base methods:\n" + methodInventory(base.bytes()));
    Info optInfo = linkEntry(opt, "W17E", "w17either", 1, List.of("int"), List.of("int"));
    Info baseInfo = linkEntry(base, "W17F", "w17either", 1, List.of("int"), List.of("int"));
    int[] optYields = new int[1];
    int[] baseYields = new int[1];
    Fiber fo = execYield(optInfo, List.of("int"), EITHER_FUEL, optYields, EITHER_N);
    Fiber fb = execYield(baseInfo, List.of("int"), EITHER_FUEL, baseYields, EITHER_N);
    // Dispatcher.run absorbs fuel yields internally (resetting fuel and
    // resuming) unless the fiber asked to return the capability, so the
    // fiber's own counter is the suspension evidence.
    check("w17: optimized either suspends and resumes", fo.yields >= 1,
        "fiber-yields=" + fo.yields);
    check("w17: baseline either suspends and resumes", fb.yields >= 1,
        "fiber-yields=" + fb.yields);
    check("w17: optimized either is exact across resumes", fo.w[0] == oracle,
        "w0=" + fo.w[0] + " oracle=" + oracle);
    check("w17: baseline either is exact across resumes", fb.w[0] == oracle,
        "w0=" + fb.w[0] + " oracle=" + oracle);
  }
}
