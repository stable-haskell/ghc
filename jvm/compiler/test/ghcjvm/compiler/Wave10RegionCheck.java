// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.AsyncHarness;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 10-4 Stage 3: bounded intra-method loop and join regions.
 *
 * <p>Reproducer loops in the benchmark shapes (a {@code ByteArray} fill
 * with a stateful write primop and a store join, an {@code Addr} scan
 * with a fused plus-delta read, an integer tail sum, a cyclic-carried
 * fibonacci, and list unboxing) must lower to same-method loops:
 * results exact, zero per-iteration Haskell frames, fuel-safe
 * backedges with yield-and-resume parity, async cancellation of a
 * tight non-allocating loop, method-bound refusal falling back to
 * ordinary lowering, and clean {@code Loader.check} plus
 * {@code -Xverify:all} verification.
 */
public final class Wave10RegionCheck {
  private Wave10RegionCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      fillRegion();
    } catch (Throwable t) {
      check("w10r: fill runs", false, String.valueOf(t));
    }
    try {
      scanRegion();
    } catch (Throwable t) {
      check("w10r: scan runs", false, String.valueOf(t));
    }
    try {
      tailSumRegion();
    } catch (Throwable t) {
      check("w10r: tailsum runs", false, String.valueOf(t));
    }
    try {
      fibCyclicRegion();
    } catch (Throwable t) {
      check("w10r: fib runs", false, String.valueOf(t));
    }
    try {
      unboxSumRegion();
    } catch (Throwable t) {
      check("w10r: unboxsum runs", false, String.valueOf(t));
    }
    try {
      fuelAndAsync();
    } catch (Throwable t) {
      check("w10r: fuel/async runs", false, String.valueOf(t));
    }
    try {
      overBudgetFallback();
    } catch (Throwable t) {
      check("w10r: fallback runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave10-region-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- JSTG builders

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conId(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", module, "d", name, null, -1);
  }

  private static Ident voidToken(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);
  private static final List<Rep> WORD8 = List.of(Rep.WORD8);
  private static final List<Rep> ADDR = List.of(Rep.ADDR);
  private static final String MODULE = "W10R";

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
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

  /** Child-first defining loader so verification can resolve the module class itself. */
  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(Wave10RegionCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void verifyBytes(Compiled c, String tag) {
    byte[] bytes = c.bytes();
    String self = c.cg().className;
    try {
      // Full module classes are this-typed (instance blocks and fields),
      // which the default verifier cannot resolve without the class
      // definition: define first, then verify against a resolver that
      // loads it (AllocationCounterFamilyCheck precedent). The returned
      // error list is asserted empty, never ignored.
      ProbeLoader loader = new ProbeLoader();
      loader.define(bytes);
      java.util.List<VerifyError> errors = ClassFile.of(
          ClassFile.ClassHierarchyResolverOption.of(
              ClassHierarchyResolver.ofClassLoading(loader)))
          .verify(bytes);
      check(tag + ": ClassFile.verify passes", errors.isEmpty(), "errors=" + errors);
    } catch (Throwable t) {
      check(tag + ": ClassFile.verify passes", false, String.valueOf(t));
    }
    try {
      Loader.check(self, self, bytes);
      check(tag + ": Loader.check passes (no <clinit>)", true, "");
    } catch (Loader.Rejected rej) {
      check(tag + ": Loader.check passes (no <clinit>)", false, String.valueOf(rej));
    }
  }

  private static long countReserve(byte[] bytes) throws Exception {
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof InvokeInstruction ii && ii.opcode() == Opcode.INVOKEVIRTUAL
            && ii.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && ii.method().name().stringValue().equals("reserve")) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countInvokeAddrAll(byte[] bytes, String addrMethod) throws Exception {
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof InvokeInstruction ii
            && ii.method().owner().asInternalName().equals("ghcjvm/rts/Addr")
            && ii.method().name().stringValue().equals(addrMethod)) {
          n++;
        }
      }
    }
    return n;
  }

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link("W10R", entry, arity, argReps, resultReps);
  }

  private record RunOutcome(Fiber fiber, int status, int yields, long pushedBefore) {}

  // ---------------------------------------------------------- fill loop

  /**
   * {@code fill arr n v8 = let j done = done in let go i = ... in go 0}:
   * the stateful {@code writeWord8Array#} worker plus a store join must
   * stay in one method with no per-iteration frames.
   */
  private static Doc fillDoc() {
    Ident st0 = voidToken(MODULE, "st");
    Ident arr = lid("arr");
    Ident n = lid("n");
    Ident v8 = lid("v8");
    Ident i = lid("i");
    Ident done = lid("done");
    Ident i2 = lid("i2");
    Ident s1 = lid("s1");
    Ident s2 = lid("s2");
    Ident go = lid("go");
    CaseE bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
        localBinder(i2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(go, List.of(new VarArg(i2))))));
    CaseE write = new CaseE(
        new OpE(primop("writeWord8Array#"),
            List.of(new VarArg(arr), new VarArg(i), new VarArg(v8), new VarArg(st0)),
            List.of(), null),
        voidBinder(s2), new AltType("multi", 2, null, null),
        List.of(new Alt("default", null, null, List.of(), bump)));
    CaseE dispatch = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(n)), INT, null),
        localBinder(s1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(lid("j"), List.of(new VarArg(i)))),
            new Alt("default", null, null, List.of(), write)));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(arr, n, v8), List.of(localBinder(i, INT)),
            dispatch, List.of(Rep.INT), false));
    Bind joinBind = new Bind(localBinder(lid("j"), INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(done, INT)),
            new App(done, List.of()), List.of(Rep.INT), false));
    LetE driver = new LetE(true, true, List.of(joinBind),
        new LetE(true, true, List.of(goBind), new App(go, List.of(new LitArg(intLit("0"))))));
    Bind entry = fun(gid(MODULE, "fill"),
        List.of(localBinder(arr, UNLIFTED), localBinder(n, INT), localBinder(v8, WORD8)),
        List.of(Rep.INT), driver);
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), Map.of(),
        Map.of(), Map.of(st0.key(), new External(st0, 0, "", "", List.of(), false)),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void fillRegion() throws Exception {
    Compiled c = compileDoc(fillDoc());
    verifyBytes(c, "w10r: fill");
    check("w10r: fill reserves once (no per-byte fiber traffic)", countReserve(c.bytes()) <= 2,
        "reserves=" + countReserve(c.bytes()));
    int n = 4096;
    ByteArray arr = new ByteArray(n);
    Info entry = linkEntry(c, "fill", 3, List.of("unlifted", "int", "word8"), List.of("int"));
    RunOutcome out = runToDone(entry, new Object[] {arr}, new long[] {n, 0xABL}, 1_000_000L);
    check("w10r: fill runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w10r: fill pushes no per-iteration frames",
        out.fiber().framesPushed - out.pushedBefore() == 0,
        "delta=" + (out.fiber().framesPushed - out.pushedBefore()));
    check("w10r: fill answers n", out.fiber().w[0] == n, "w0=" + out.fiber().w[0]);
    byte[] want = new byte[n];
    java.util.Arrays.fill(want, (byte) 0xAB);
    check("w10r: fill writes the exact bytes", java.util.Arrays.equals(want, arr.payload()),
        "bytes differ");
  }

  // ---------------------------------------------------------- addr scan

  /**
   * {@code scan base n = go base 0 n 0} with {@code go base i n acc =
   * case plusAddr# base i of r -> case indexWord8OffAddr# r 0 of w ->
   * go base (i+1) n (acc+w)}: the fused read keeps the scan in-method
   * with no transient and no per-byte frames.
   */
  private static Doc scanDoc() {
    Ident base = lid("base");
    Ident n = lid("n");
    Ident go = lid("go");
    Ident i = lid("i");
    Ident acc = lid("acc");
    Ident r = lid("r");
    Ident w = lid("w");
    Ident acc2 = lid("acc2");
    Ident i2 = lid("i2");
    Ident b8c = lid("b8c");
    CaseE back = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
        localBinder(i2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(lid("w2"))), INT, null),
                localBinder(acc2, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(go, List.of(new VarArg(base), new VarArg(i2), new VarArg(n),
                        new VarArg(acc2)))))))));
    CaseE read = new CaseE(
        new OpE(primop("indexWord8OffAddr#"), List.of(new VarArg(r), new LitArg(intLit("0"))),
            List.of(Rep.WORD8), null),
        localBinder(w, List.of(Rep.WORD8)), new AltType("prim", 0, null, Rep.WORD8),
        List.of(new Alt("default", null, null, List.of(), widened(back))));
    CaseE plus = new CaseE(
        new OpE(primop("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), read)));
    CaseE dispatch = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(n)), INT, null),
        localBinder(b8c, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), plus)));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(base, ADDR),
            localBinder(i, INT), localBinder(n, INT), localBinder(acc, INT)), dispatch,
            List.of(Rep.INT), false));
    Bind entry = fun(gid(MODULE, "scan"),
        List.of(localBinder(base, ADDR), localBinder(n, INT)), List.of(Rep.INT),
        new App(go, List.of(new VarArg(base), new LitArg(intLit("0")), new VarArg(n),
            new LitArg(intLit("0")))));
    return scanDocTail(entry, goBind);
  }

  /**
   * Frontend-style {@code Word8# -> Int#} widening: the scan body is built
   * against {@code w2}, bound here from the {@code WORD8} read result.
   */
  private static Expr widened(Expr body) {
    Ident w = lid("w");
    Ident ww = lid("ww");
    Ident w2 = lid("w2");
    return new CaseE(
        new OpE(primop("word8ToWord#"), List.of(new VarArg(w)), List.of(Rep.WORD), null),
        localBinder(ww, List.of(Rep.WORD)), new AltType("prim", 0, null, Rep.WORD),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("word2Int#"), List.of(new VarArg(ww)), List.of(Rep.INT), null),
                localBinder(w2, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(), body))))));
  }

  private static Doc scanDocTail(Bind entry, Bind goBind) {
    Doc inner = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))),
        Map.of(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    // Splice the local worker into the entry body.
    Bind entryWithGo = new Bind(entry.binder(),
        new Closure("reentrant", "none", List.of(),
            ((Closure) entry.rhs()).args(),
            new LetE(false, true, List.of(goBind), ((Closure) entry.rhs()).body()),
            ((Closure) entry.rhs()).typeReps(), false));
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entryWithGo))),
        Map.of(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void scanRegion() throws Exception {
    Compiled c = compileDoc(scanDoc());
    verifyBytes(c, "w10r: scan");
    check("w10r: scan allocates no transient",
        countInvokeAddrAll(c.bytes(), "plus") == 0,
        "plus calls=" + countInvokeAddrAll(c.bytes(), "plus"));
    check("w10r: scan fuses the loop read",
        countInvokeAddrAll(c.bytes(), "readInt8OffPlus") == 1,
        "readInt8OffPlus calls=" + countInvokeAddrAll(c.bytes(), "readInt8OffPlus"));
    check("w10r: scan reserves once (no per-byte fiber traffic)", countReserve(c.bytes()) <= 2,
        "reserves=" + countReserve(c.bytes()));
    int n = 256;
    try (NativeSegment seg = new NativeSegment(n)) {
      long want = 0;
      for (int k = 0; k < n; k++) {
        byte v = (byte) (k * 7 + 3);
        seg.addr(k).writeInt8Off(0, v);
        want += v & 0xFFL;
      }
      Info entry = linkEntry(c, "scan", 2, List.of("addr", "int"), List.of("int"));
      RunOutcome out =
          runToDone(entry, new Object[] {seg.addr(0)}, new long[] {n}, 1_000_000L);
      check("w10r: scan runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10r: scan pushes no per-iteration frames",
          out.fiber().framesPushed - out.pushedBefore() == 0,
          "delta=" + (out.fiber().framesPushed - out.pushedBefore()));
      check("w10r: scan checksums exactly", out.fiber().w[0] == want, "w0=" + out.fiber().w[0]);
    }
  }

  // ---------------------------------------------------------- tail sum

  /**
   * {@code tsum n = go 0 n} with {@code go acc n = case n ==# 0 of
   * { 1 -> acc; _ -> go (acc+n) (n-1) }}: the integer tail loop stays
   * in-method with a fuel-polled backedge.
   */
  private static Doc tailSumDoc() {
    Ident go = lid("go");
    Ident acc = lid("acc");
    Ident n = lid("n");
    Ident s = lid("s");
    Ident m = lid("m");
    Ident b8c = lid("b8c");
    CaseE back = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(n)), INT, null),
                localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(go, List.of(new VarArg(s), new VarArg(m)))))))));
    CaseE dispatch = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(b8c, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), back)));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(acc, INT),
            localBinder(n, INT)), dispatch, List.of(Rep.INT), false));
    Bind entry = fun(gid(MODULE, "tsum"), List.of(localBinder(n, INT)), List.of(Rep.INT),
        new LetE(false, true, List.of(goBind),
            new App(go, List.of(new LitArg(intLit("0")), new VarArg(n)))));
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), Map.of(),
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void tailSumRegion() throws Exception {
    Compiled c = compileDoc(tailSumDoc());
    verifyBytes(c, "w10r: tailsum");
    Info entry = linkEntry(c, "tsum", 1, List.of("int"), List.of("int"));
    RunOutcome out = runToDone(entry, new Object[] {}, new long[] {100L}, 1_000_000L);
    check("w10r: tailsum runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w10r: tailsum pushes no per-iteration frames",
        out.fiber().framesPushed - out.pushedBefore() == 0,
        "delta=" + (out.fiber().framesPushed - out.pushedBefore()));
    check("w10r: tailsum answers 5050", out.fiber().w[0] == 5050L, "w0=" + out.fiber().w[0]);
    RunOutcome tiny = runToDone(entry, new Object[] {}, new long[] {100L}, 1L);
    check("w10r: tailsum resumes from fuel 1 with the same answer",
        tiny.status() == Abi.DONE && tiny.yields() >= 1 && tiny.fiber().w[0] == 5050L,
        "status=" + tiny.status() + " yields=" + tiny.yields() + " w0=" + tiny.fiber().w[0]);
  }

  // ---------------------------------------------------------- cyclic fib

  /**
   * {@code fib n = go 0 1 n} with {@code go a b n = case n ==# 0 of
   * { 1 -> a; _ -> go b (a+b) (n-1) }}: the parallel backedge move must
   * not clobber the cyclic carry ({@code fib 10 = 55}).
   */
  private static Doc fibDoc() {
    Ident go = lid("go");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident n = lid("n");
    Ident s = lid("s");
    Ident m = lid("m");
    Ident b8c = lid("b8c");
    CaseE back = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null),
                localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(go, List.of(new VarArg(b), new VarArg(s), new VarArg(m)))))))));
    CaseE dispatch = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(b8c, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), back)));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(a, INT),
            localBinder(b, INT), localBinder(n, INT)), dispatch, List.of(Rep.INT), false));
    Bind entry = fun(gid(MODULE, "fib"), List.of(localBinder(n, INT)), List.of(Rep.INT),
        new LetE(false, true, List.of(goBind),
            new App(go, List.of(new LitArg(intLit("0")), new LitArg(intLit("1")),
                new VarArg(n)))));
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), Map.of(),
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void fibCyclicRegion() throws Exception {
    Compiled c = compileDoc(fibDoc());
    verifyBytes(c, "w10r: fib");
    Info entry = linkEntry(c, "fib", 1, List.of("int"), List.of("int"));
    RunOutcome out = runToDone(entry, new Object[] {}, new long[] {10L}, 1_000_000L);
    check("w10r: fib runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w10r: fib pushes no per-iteration frames",
        out.fiber().framesPushed - out.pushedBefore() == 0,
        "delta=" + (out.fiber().framesPushed - out.pushedBefore()));
    check("w10r: fib answers 55", out.fiber().w[0] == 55L, "w0=" + out.fiber().w[0]);
    RunOutcome tiny = runToDone(entry, new Object[] {}, new long[] {10L}, 3L);
    check("w10r: fib resumes from fuel 3 with the same answer",
        tiny.status() == Abi.DONE && tiny.fiber().w[0] == 55L,
        "status=" + tiny.status() + " yields=" + tiny.yields() + " w0=" + tiny.fiber().w[0]);
  }

  // ---------------------------------------------------------- unboxed list fold

  private static Constructor nilCtor() {
    return new Constructor(conId(MODULE, "Nil"), null, 0, 0, List.of(), null);
  }

  private static Constructor consCtor() {
    return new Constructor(conId(MODULE, "Cons"), null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED),
        null);
  }

  private static Constructor ihCtor() {
    return new Constructor(conId(MODULE, "Ih"), null, 2, 1, List.of(Rep.INT), null);
  }

  /**
   * {@code usum xs acc = case xs of { Nil -> acc; Cons h t ->
   * case h of Ih hi -> usum t (acc+hi) }}}: constructor dispatch with
   * single-constructor unboxing over a list spine.
   */
  private static Doc unboxSumDoc() {
    Ident go = lid("usum");
    Ident xs = lid("xs");
    Ident acc = lid("acc");
    Ident h = lid("h");
    Ident t = lid("t");
    Ident hi = lid("hi");
    Ident s = lid("s");
    CaseE add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(hi)), INT, null),
        localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(go, List.of(new VarArg(t), new VarArg(s))))));
    Ident wild = lid("wild");
    CaseE unbox = new CaseE(new App(h, List.of()),
        localBinder(wild, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(MODULE, "Ih"), null,
            List.of(localBinder(hi, INT)), add)));
    CaseE dispatch = new CaseE(new App(xs, List.of()),
        localBinder(wild, LIFTED), new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", conId(MODULE, "Nil"), null, List.of(),
                new App(acc, List.of())),
            new Alt("data", conId(MODULE, "Cons"), null,
                List.of(localBinder(h, LIFTED), localBinder(t, LIFTED)), unbox)));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs, LIFTED),
            localBinder(acc, INT)), dispatch, List.of(Rep.INT), false));
    Bind entry = fun(gid(MODULE, "usum"),
        List.of(localBinder(xs, LIFTED), localBinder(acc, INT)), List.of(Rep.INT),
        new LetE(false, true, List.of(goBind),
            new App(go, List.of(new VarArg(xs), new VarArg(acc)))));
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(nilCtor().id().key(), nilCtor());
    ctors.put(consCtor().id().key(), consCtor());
    ctors.put(ihCtor().id().key(), ihCtor());
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Con ihCell(long v) {
    return Con.make(Info.constructor("W10R:Ih", 2, new byte[] {Abi.REP_INT}), new long[] {v},
        new Object[0]);
  }

  private static void unboxSumRegion() throws Exception {
    Compiled c = compileDoc(unboxSumDoc());
    verifyBytes(c, "w10r: unboxsum");
    Con nil = Con.make(Info.constructor("W10R:Nil", 0, new byte[0]), new long[0], new Object[0]);
    // Cons carries (LIFTED, LIFTED): the Ih box then the tail.
    Con boxed = nil;
    for (long k = 10; k >= 1; k--) {
      boxed = Con.make(Info.constructor("W10R:Cons", 1,
          new byte[] {Abi.REP_REF, Abi.REP_REF}), new long[0],
          new Object[] {ihCell(k), boxed});
    }
    Info entry = linkEntry(c, "usum", 2, List.of("lifted", "int"), List.of("int"));
    // usum threads (xs, acc): refs[0] = list, words[0] = acc.
    RunOutcome out = runToDone(entry, new Object[] {boxed}, new long[] {0L}, 1_000_000L);
    check("w10r: unboxsum runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w10r: unboxsum folds 1..10 to 55", out.fiber().w[0] == 55L,
        "w0=" + out.fiber().w[0]);
  }

  // ---------------------------------------------------------- fuel + async

  private static void fuelAndAsync() throws Exception {
    Compiled c = compileDoc(scanDoc());
    int n = 20_000;
    try (NativeSegment seg = new NativeSegment(n)) {
      long want = 0;
      for (int k = 0; k < n; k++) {
        byte v = (byte) (k * 13 + 5);
        seg.addr(k).writeInt8Off(0, v);
        want += v & 0xFFL;
      }
      Info entry = linkEntry(c, "scan", 2, List.of("addr", "int"), List.of("int"));
      RunOutcome out =
          runToDone(entry, new Object[] {seg.addr(0)}, new long[] {n}, 100L);
      check("w10r: low fuel still runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w10r: low fuel preempts and resumes", out.yields() >= 1, "yields=" + out.yields());
      check("w10r: low fuel checksums exactly", out.fiber().w[0] == want,
          "w0=" + out.fiber().w[0]);
    }
    // A pending async request preempts the tight non-allocating scan at its
    // fuel-polled backedge (cancel-O0 safety). The fiber first enters the
    // generated self-tail loop with nothing queued: the host observes
    // several resumable YIELDs (each a fuel-polled backedge after executing
    // the loop body) and only then queues cancellation, so the test proves
    // delivery at a live backedge rather than before loop entry.
    Compiled c2 = compileDoc(scanDoc());
    Info entry2 = linkEntry(c2, "scan", 2, List.of("addr", "int"), List.of("int"));
    int n2 = 20_000;
    try (NativeSegment seg2 = new NativeSegment(n2)) {
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(8, 2)) {
        check("w10r: async reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.r[0] = seg2.addr(0);
      f.w[0] = n2;
      AsyncHarness harness = new AsyncHarness();
      f.asyncHarness = harness;
      f.next = entry2;
      // Progress proof: three consecutive resumable suspensions. Each YIELD
      // is a completed backedge iteration of the generated self-tail loop,
      // so three of them prove the loop body ran repeatedly (iters > 0)
      // instead of cancelling during entry dispatch. The low budget is
      // re-armed before every run: a YIELD resets fuel to the fiber
      // default, so without re-arming the second run would finish the
      // whole scan without suspending.
      int spins = 0;
      int status = -1;
      while (spins < 3) {
        f.fuel = 100L;
        status = Dispatcher.run(f);
        if (status != Abi.YIELD) {
          break;
        }
        spins++;
      }
      check("w10r: async target spins its backedge before cancel",
          status == Abi.YIELD && spins == 3,
          "status=" + status + " spins=" + spins + " fault=" + f.faultMessage());
      if (status != Abi.YIELD) {
        return;
      }
      HsException kill = new HsException(HsException.USER, "w10r-cancel");
      harness.throwTo(f, kill, "w10r-scan");
      status = Dispatcher.run(f);
      while (status == Abi.YIELD) {
        status = Dispatcher.run(f);
      }
      check("w10r: async cancels the scan loop to uncaught",
          status == Abi.FAULT && f.faultMessage() != null
              && f.faultMessage().contains("uncaught"),
          "status=" + status + " fault=" + f.faultMessage());
      check("w10r: async keeps the exception identity", f.raised == kill, "raised=" + f.raised);
      check("w10r: async empties the explicit stack",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    }
  }

  // ---------------------------------------------------------- over-budget fallback

  /**
   * A 130-step sequential join body exceeds the inline region budgets and
   * must refuse cleanly back to block lowering while still answering
   * exactly.
   */
  private static Doc overBudgetDoc() {
    Ident go = lid("big");
    Ident x0 = lid("x0");
    Expr body = new App(lid("x130"), List.of());
    for (int k = 130; k >= 1; k--) {
      Ident xk = lid("x" + k);
      Ident prev = k == 1 ? x0 : lid("x" + (k - 1));
      final Expr tail = body;
      final Ident cur = xk;
      final Ident pv = prev;
      body = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(pv), new LitArg(intLit("1"))), INT, null),
          localBinder(cur, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), tail)));
    }
    Bind joinBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(x0, INT)), body,
            List.of(Rep.INT), false));
    LetE driver = new LetE(true, false, List.of(joinBind),
        new App(go, List.of(new LitArg(intLit("0")))));
    Ident dummy = lid("dummy");
    Bind entry = fun(gid(MODULE, "big"), List.of(localBinder(dummy, INT)), List.of(Rep.INT),
        driver);
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), Map.of(),
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void overBudgetFallback() throws Exception {
    Compiled c;
    try {
      c = compileDoc(overBudgetDoc());
    } catch (IllegalStateException t) {
      check("w10r: over-budget compiles", false, String.valueOf(t));
      return;
    }
    check("w10r: over-budget compiles", true, "");
    verifyBytes(c, "w10r: over-budget");
    Info entry = linkEntry(c, "big", 1, List.of("int"), List.of("int"));
    RunOutcome out = runToDone(entry, new Object[] {}, new long[] {0L}, 1_000_000L);
    check("w10r: over-budget falls back and answers 130", out.status() == Abi.DONE
        && out.fiber().w[0] == 130L,
        "status=" + out.status() + " w0=" + out.fiber().w[0]
            + " fault=" + out.fiber().faultMessage());
  }

  private static RunOutcome runToDone(Info entry, Object[] refs, long[] words, long fuel) {
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    if (refs != null) {
      System.arraycopy(refs, 0, f.r, 0, refs.length);
    }
    if (words != null) {
      System.arraycopy(words, 0, f.w, 0, words.length);
    }
    f.fuel = fuel;
    f.next = entry;
    long pushedBefore = f.framesPushed;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    return new RunOutcome(f, status, yields, pushedBefore);
  }
}
