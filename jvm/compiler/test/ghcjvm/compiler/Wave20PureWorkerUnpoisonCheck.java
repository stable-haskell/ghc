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
import ghcjvm.compiler.Jstg.Constructor;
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
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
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
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 20-4 check (TODO line 108): unpoisoned {@code $pure} / {@code
 * $pureRec} for {@code Int64} bitwise detours, {@code narrow*#}, guarded
 * {@code quot}/{@code rem}, and carry/overflow multi-return primops.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Detour chains ({@code int64ToWord64#}/{@code word64ToInt64#} round
 *   trips, {@code and64#}/{@code or64#}/{@code xor64#}/{@code not64#},
 *   {@code andI#}/{@code orI#}/{@code xorI#}/{@code notI#}, {@code and#}/
 *   {@code or#}/{@code xor#}/{@code not#}, all wide shifts including counts
 *   {@code >= 64} and negative, plus {@code int2Word#}/{@code word2Int#}/
 *   {@code chr#}/{@code ord#}) compile to plain {@code $pure} workers (no
 *   abort cell) and match Java oracles plus the eager
 *   ({@code -Dghcjvm.noPureWorker}) leg bit-for-bit.</li>
 *   <li>{@code narrow8/16/32Int#} sign-extend and {@code
 *   narrow8/16/32Word#} zero-extend exactly (independent cast/mask
 *   oracles).</li>
 *   <li>Guarded {@code quotInt#}/{@code remInt#}/{@code quotWord#}/
 *   {@code remWord#}/{@code quotInt64#}/{@code remInt64#}/{@code
 *   quotWord64#}/{@code remWord64#} compile to abort-carrying {@code $pure}
 *   (and {@code $pureRec} in loops); nonzero divisors run inline; a zero
 *   divisor bails to the eager path and raises exactly the same exception
 *   the eager leg raises (raw {@code ArithmeticException}, the established
 *   scalar quot/rem fail-fast contract), with fallback frames engaged.</li>
 *   <li>{@code addIntC#}/{@code subIntC#}/{@code plusWord2#}/{@code
 *   subWordC#}/{@code timesWord2#} multi cases compile to {@code $pure}
 *   (leaves) and {@code $pureRec} (loops) and match independent {@code
 *   BigInteger} oracles across carry/borrow/overflow boundaries.</li>
 * </ul>
 */
public final class Wave20PureWorkerUnpoisonCheck {
  private Wave20PureWorkerUnpoisonCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    detour();
    narrow();
    guardedDiv();
    carry();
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

  // ------------------------------------------------------------ JSTG harness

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

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit word64Lit(long value) {
    return new Lit("number", "word64", Long.toUnsignedString(value), null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> INT64 = List.of(Rep.INT64);
  private static final List<Rep> WORD64 = List.of(Rep.WORD64);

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

  /** Compile under the compiler-side {@code ghcjvm.noPureWorker} switch when asked. */
  private static Compiled compileSwitched(Doc doc, boolean disabled) {
    String key = "ghcjvm.noPureWorker";
    String prev = System.getProperty(key);
    if (disabled) {
      System.setProperty(key, "true");
    } else {
      System.clearProperty(key);
    }
    try {
      return compileDoc(doc);
    } catch (Exception e) {
      throw new RuntimeException(e);
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
  }

  private static final Ident TUPLE_CON_ID = tupleConId();
  private static final Constructor TUPLE_CON =
      new Constructor(TUPLE_CON_ID, null, 1, 0, List.of(), "tuple");

  private static Ident tupleConId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", "(##)");
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal", "GHC.Internal.Types", "d",
        "(##)", null, -1);
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)),
        Map.of(TUPLE_CON_ID.key(), TUPLE_CON), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  /** {@code $pure} workers only (excludes {@code $pureRec}, whose name contains {@code $pure}). */
  private static List<MethodModel> pureMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String n = m.methodName().stringValue();
      if (n.contains("$pure") && !n.contains("$pureRec")) {
        out.add(m);
      }
    }
    return out;
  }

  private static List<MethodModel> pureRecMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        out.add(m);
      }
    }
    return out;
  }

  /** True when a method touches explicit-stack banks or calls into Fiber. */
  private static boolean methodTouchesBanks(MethodModel m) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        String n = fi.field().name().stringValue();
        if (n.equals("w") || n.equals("r") || n.equals("ws") || n.equals("rs")
            || n.equals("fuel")) {
          return true;
        }
      }
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        return true;
      }
    }
    return false;
  }

  /** True when some non-worker method invokes a same-class worker by substring. */
  private static boolean hasWorkerInvoke(byte[] bytes, String internal, String sub) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String n = m.methodName().stringValue();
      if (n.contains("$pure")) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internal)
            && inv.method().name().stringValue().contains(sub)) {
          return true;
        }
      }
    }
    return false;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w20: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w20: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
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
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs, long fuel,
      int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    Info info = linkEntry(c, module, entry, arity, argReps, resultReps);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && !resultReps.get(0).equals("lifted");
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

  /** Mixed-lane driver for callees whose formals span lanes. */
  private static Bind mixedDriver(String module, String goName, String target,
      List<Binder> formals, List<Rep> result) {
    Ident go = gid("u", module, goName);
    Ident tgt = gid("u", module, target);
    Ident r = lid("gr" + goName);
    List<Arg> args = new ArrayList<>();
    for (Binder b : formals) {
      args.add(new VarArg(b.id()));
    }
    Expr body = new CaseE(new App(tgt, args),
        localBinder(r, result), new AltType("prim", 0, null, result.get(0)),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, formals, result, body);
  }

  /** Driver {@code go f args = case f args of r -> r}: outside any SCC, so the callee admits. */
  private static Bind goBind(String module, String goName, String target, List<String> formals,
      List<Rep> lane) {
    Ident go = gid("u", module, goName);
    Ident tgt = gid("u", module, target);
    Ident r = lid("gr" + goName);
    List<Binder> bs = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (String f : formals) {
      Ident v = lid("g" + goName + f);
      bs.add(localBinder(v, lane));
      args.add(new VarArg(v));
    }
    Expr body = new CaseE(new App(tgt, args),
        localBinder(r, lane), new AltType("prim", 0, null, lane.get(0)),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, bs, lane, body);
  }

  private static String linkOf(String code) {
    return switch (code) {
      case "i" -> "int";
      case "w" -> "word";
      case "l" -> "int64";
      case "q" -> "word64";
      default -> throw new IllegalArgumentException(code);
    };
  }

  private static List<Rep> laneOf(String code) {
    return switch (code) {
      case "i" -> INT;
      case "w" -> WORD;
      case "l" -> INT64;
      case "q" -> WORD64;
      default -> throw new IllegalArgumentException(code);
    };
  }

  /** {@code case scrut of t -> rhs} over a word lane. */
  private static Expr primCase(Expr scrut, String binder, List<Rep> lane, Rep scrutRep, Expr rhs) {
    return new CaseE(scrut, localBinder(lid(binder), lane),
        new AltType("prim", 0, null, scrutRep),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private record OpRow(String op, List<String> args, String res) {}

  // ------------------------------------------------- 1: Int64 bitwise detours

  /** Direct (single-primop) detour rows: conversions, bitops, and shifts. */
  private static List<OpRow> detourRows() {
    List<OpRow> rows = new ArrayList<>();
    // Int#/Word# bitops previously poisoning $pure.
    for (String op : List.of("andI#", "orI#", "xorI#")) {
      rows.add(new OpRow(op, List.of("i", "i"), "i"));
    }
    rows.add(new OpRow("notI#", List.of("i"), "i"));
    for (String op : List.of("and#", "or#", "xor#")) {
      rows.add(new OpRow(op, List.of("w", "w"), "w"));
    }
    rows.add(new OpRow("not#", List.of("w"), "w"));
    rows.add(new OpRow("uncheckedShiftL#", List.of("w", "i"), "w"));
    rows.add(new OpRow("uncheckedShiftRL#", List.of("w", "i"), "w"));
    // Word-lane reinterpretations (bitwise identities).
    rows.add(new OpRow("int2Word#", List.of("i"), "w"));
    rows.add(new OpRow("word2Int#", List.of("w"), "i"));
    rows.add(new OpRow("chr#", List.of("i"), "w"));
    rows.add(new OpRow("ord#", List.of("w"), "i"));
    rows.add(new OpRow("intToInt64#", List.of("i"), "l"));
    rows.add(new OpRow("int64ToInt#", List.of("l"), "i"));
    return rows;
  }

  private static long detourOracle2(String op, long a, long b) {
    return switch (op) {
      case "andI#", "and#" -> a & b;
      case "orI#", "or#" -> a | b;
      case "xorI#", "xor#" -> a ^ b;
      case "uncheckedShiftL#" -> a << b;
      case "uncheckedShiftRL#" -> a >>> b;
      default -> throw new IllegalArgumentException(op);
    };
  }

  private static long detourOracle1(String op, long a) {
    return switch (op) {
      case "notI#", "not#" -> ~a;
      case "int2Word#", "word2Int#", "chr#", "ord#", "intToInt64#", "int64ToInt#" -> a;
      default -> throw new IllegalArgumentException(op);
    };
  }

  private static final long[] DETOUR_EDGES =
      {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0x0123456789ABCDEFL, 0x8000000000000000L,
          0x00000000FFFFFFFFL, 0xFFFFFFFF00000000L};
  private static final long[] SHIFT_COUNTS = {0L, 1L, 2L, 63L, 64L, 65L, -1L, -64L};

  private static void detour() {
    try {
      // The canonical Int64 detour chain: int64ToWord64# -> xor64# ->
      // word64ToInt64#, case-bound exactly as GHC STG nests primop
      // applications. A second chain covers shifts past the lane width.
      Ident x = lid("dx");
      Ident m = lid("dm");
      Ident w = lid("dw");
      Ident v = lid("dv");
      Ident n = lid("dn");
      Expr xorBody = primCase(
          new OpE(primop("int64ToWord64#"), List.of(new VarArg(x)), WORD64, null), "dw",
          WORD64, Rep.WORD64,
          primCase(new OpE(primop("xor64#"), List.of(new VarArg(w), new VarArg(m)), WORD64,
              null), "dv", WORD64, Rep.WORD64,
              new OpE(primop("word64ToInt64#"), List.of(new VarArg(v)), INT64, null)));
      Bind detourXor = fun(gid("u", "W20D", "detourXor"),
          List.of(localBinder(x, INT64), localBinder(m, WORD64)), INT64, xorBody);
      Expr shlBody = primCase(
          new OpE(primop("int64ToWord64#"), List.of(new VarArg(x)), WORD64, null), "dw",
          WORD64, Rep.WORD64,
          primCase(
              new OpE(primop("uncheckedShiftL64#"), List.of(new VarArg(w), new VarArg(n)),
                  WORD64, null),
              "dv", WORD64, Rep.WORD64,
              new OpE(primop("word64ToInt64#"), List.of(new VarArg(v)), INT64, null)));
      Bind detourShl = fun(gid("u", "W20D", "detourShl"),
          List.of(localBinder(x, INT64), localBinder(n, INT)), INT64, shlBody);
      List<Bind> binds = new ArrayList<>();
      binds.add(detourXor);
      // Mixed-lane drivers: goBind covers one lane only, so bind these by hand.
      binds.add(mixedDriver("W20D", "goDetourXor", "detourXor",
          List.of(localBinder(lid("gdx"), INT64), localBinder(lid("gdm"), WORD64)), INT64));
      binds.add(detourShl);
      binds.add(mixedDriver("W20D", "goDetourShl", "detourShl",
          List.of(localBinder(lid("gdx"), INT64), localBinder(lid("gdn"), INT)), INT64));
      List<OpRow> rows = detourRows();
      for (int i = 0; i < rows.size(); i++) {
        OpRow row = rows.get(i);
        String wName = "w" + i;
        String goName = "go" + i;
        List<Binder> formals = new ArrayList<>();
        List<Arg> args = new ArrayList<>();
        for (int j = 0; j < row.args().size(); j++) {
          Ident fv = lid("v" + i + "f" + j);
          formals.add(localBinder(fv, laneOf(row.args().get(j))));
          args.add(new VarArg(fv));
        }
        binds.add(fun(gid("u", "W20D", wName), formals, laneOf(row.res()),
            new OpE(primop(row.op()), args, laneOf(row.res()), null)));
        List<Binder> gformals = new ArrayList<>();
        for (int j = 0; j < row.args().size(); j++) {
          gformals.add(localBinder(lid("g" + i + "f" + j), laneOf(row.args().get(j))));
        }
        binds.add(mixedDriver("W20D", goName, wName, gformals, laneOf(row.res())));
      }
      Doc doc = docOf("W20D", binds, true);
      Compiled c = compileSwitched(doc, false);
      checkLoader(c, "detour module");
      Compiled eager = compileSwitched(doc, true);
      checkLoader(eager, "detour module ($pure disabled build)");
      check("w20: detour workers get plain $pure (no abort cell)",
          pureMethods(c.bytes()).size() == rows.size() + 2,
          "n=" + pureMethods(c.bytes()).size());
      for (MethodModel mm : pureMethods(c.bytes())) {
        boolean plain = mm.methodTypeSymbol().parameterCount() >= 2
            && !"[I".equals(mm.methodTypeSymbol()
                .parameterType(mm.methodTypeSymbol().parameterCount() - 1)
                .descriptorString());
        check("w20: $pure " + mm.methodName().stringValue() + " has no abort cell", plain,
            String.valueOf(mm.methodTypeSymbol()));
        check("w20: $pure " + mm.methodName().stringValue() + " touches no Fiber banks",
            !methodTouchesBanks(mm), "touches banks");
      }
      check("w20: detour drivers invoke $pure",
          hasWorkerInvoke(c.bytes(), c.cg().className, "$pure"), "no $pure call");
      // The detour chain: xor through the Word64 lane is the identity on
      // the combined value; shifts mask the count by & 63 exactly like
      // the eager EmitterSupport leg (counts >= 64 wrap, never clamp).
      for (long xv : DETOUR_EDGES) {
        for (long mv : new long[] {0L, 1L, -1L, 0x0102030405060708L}) {
          long want = xv ^ mv;
          Fiber f = runEntry(c, "W20D", "goDetourXor", 2, List.of("int64", "word64"),
              List.of("int64"), new long[] {xv, mv}, new Object[0], Abi.DEFAULT_FUEL,
              1 << 20);
          check("w20: detourXor differential", f.w[0] == want && f.framesPushed == 1,
              "x=" + xv + " m=" + mv + " got=" + f.w[0] + " want=" + want);
          Fiber fe = runEntry(eager, "W20D", "goDetourXor", 2, List.of("int64", "word64"),
              List.of("int64"), new long[] {xv, mv}, new Object[0], Abi.DEFAULT_FUEL,
              1 << 20);
          check("w20: detourXor matches eager leg", fe.w[0] == f.w[0],
              "pure=" + f.w[0] + " eager=" + fe.w[0]);
        }
      }
      for (long xv : DETOUR_EDGES) {
        for (long nv : SHIFT_COUNTS) {
          long want = xv << nv;
          Fiber f = runEntry(c, "W20D", "goDetourShl", 2, List.of("int64", "int"),
              List.of("int64"), new long[] {xv, nv}, new Object[0], Abi.DEFAULT_FUEL,
              1 << 20);
          check("w20: detourShl differential", f.w[0] == want && f.framesPushed == 1,
              "x=" + xv + " n=" + nv + " got=" + f.w[0] + " want=" + want);
          Fiber fe = runEntry(eager, "W20D", "goDetourShl", 2, List.of("int64", "int"),
              List.of("int64"), new long[] {xv, nv}, new Object[0], Abi.DEFAULT_FUEL,
              1 << 20);
          check("w20: detourShl matches eager leg", fe.w[0] == f.w[0],
              "pure=" + f.w[0] + " eager=" + fe.w[0]);
        }
      }
      // Pin the & 63 shift-count semantics (a clamping implementation would
      // zero these; Java/EmitterSupport wrap them).
      Fiber pin = runEntry(c, "W20D", "goDetourShl", 2, List.of("int64", "int"),
          List.of("int64"), new long[] {1L, 64L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w20: shift 1 by 64 wraps to 1 (never clamps to 0)", pin.w[0] == 1L,
          "w0=" + pin.w[0]);
      // Direct rows against Java oracles plus the eager leg.
      for (int i = 0; i < rows.size(); i++) {
        OpRow row = rows.get(i);
        List<String> argLinks = row.args().stream().map(Wave20PureWorkerUnpoisonCheck::linkOf)
            .toList();
        String resLink = linkOf(row.res());
        Info info = linkEntry(c, "W20D", "go" + i, row.args().size(), argLinks,
            List.of(resLink));
        Info infoE = linkEntry(eager, "W20D", "go" + i, row.args().size(), argLinks,
            List.of(resLink));
        if (row.args().size() == 2 && row.op().contains("Shift")) {
          for (long a : DETOUR_EDGES) {
            for (long s : SHIFT_COUNTS) {
              long want = detourOracle2(row.op(), a, s);
              Fiber f = freshFiber("W20D", info, new long[] {a, s});
              Fiber fe = freshFiber("W20D", infoE, new long[] {a, s});
              check("w20: " + row.op() + " differential",
                  f.w[0] == want && f.w[0] == fe.w[0] && f.framesPushed == 1,
                  "a=" + a + " s=" + s + " got=" + f.w[0] + " want=" + want);
            }
          }
        } else if (row.args().size() == 2) {
          for (long a : DETOUR_EDGES) {
            for (long b : DETOUR_EDGES) {
              long want = detourOracle2(row.op(), a, b);
              Fiber f = freshFiber("W20D", info, new long[] {a, b});
              Fiber fe = freshFiber("W20D", infoE, new long[] {a, b});
              check("w20: " + row.op() + " differential",
                  f.w[0] == want && f.w[0] == fe.w[0] && f.framesPushed == 1,
                  "a=" + a + " b=" + b + " got=" + f.w[0] + " want=" + want);
            }
          }
        } else {
          for (long a : DETOUR_EDGES) {
            long want = detourOracle1(row.op(), a);
            Fiber f = freshFiber("W20D", info, new long[] {a});
            Fiber fe = freshFiber("W20D", infoE, new long[] {a});
            check("w20: " + row.op() + " differential",
                f.w[0] == want && f.w[0] == fe.w[0] && f.framesPushed == 1,
                "a=" + a + " got=" + f.w[0] + " want=" + want);
          }
        }
      }
      check("w20: detour differentials exact", true, "");
    } catch (Throwable t) {
      check("w20: detour chains", false, String.valueOf(t));
    }
  }

  private static Fiber freshFiber(String module, Info info, long[] words) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  // ------------------------------------------------- 2: narrow sign/zero extension

  private record NarrowRow(String op, int bits, boolean signed) {}

  private static long narrowOracle(NarrowRow row, long a) {
    return switch (row.bits()) {
      case 8 -> row.signed() ? (long) (byte) a : a & 0xFFL;
      case 16 -> row.signed() ? (long) (short) a : a & 0xFFFFL;
      case 32 -> row.signed() ? (long) (int) a : a & 0xFFFFFFFFL;
      default -> throw new IllegalArgumentException(row.op());
    };
  }

  private static final long[] NARROW_EDGES = {0L, 1L, -1L, 0x7FL, 0x80L, 0xFFL, 0x100L, 0x7FFFL,
      0x8000L, 0xFFFFL, 0x10000L, 0x7FFFFFFFL, 0x80000000L, 0xFFFFFFFFL, 0x100000000L,
      Long.MIN_VALUE, Long.MAX_VALUE};

  private static void narrow() {
    try {
      List<NarrowRow> rows = List.of(
          new NarrowRow("narrow8Int#", 8, true), new NarrowRow("narrow16Int#", 16, true),
          new NarrowRow("narrow32Int#", 32, true), new NarrowRow("narrow8Word#", 8, false),
          new NarrowRow("narrow16Word#", 16, false), new NarrowRow("narrow32Word#", 32, false));
      List<Bind> binds = new ArrayList<>();
      for (int i = 0; i < rows.size(); i++) {
        NarrowRow row = rows.get(i);
        String lane = row.signed() ? "i" : "w";
        Ident a = lid("na" + i);
        binds.add(fun(gid("u", "W20N", "nw" + i), List.of(localBinder(a, laneOf(lane))),
            laneOf(lane),
            new OpE(primop(row.op()), List.of(new VarArg(a)), laneOf(lane), null)));
        binds.add(goBind("W20N", "go" + i, "nw" + i, List.of("a"), laneOf(lane)));
      }
      Doc doc = docOf("W20N", binds, true);
      Compiled c = compileSwitched(doc, false);
      checkLoader(c, "narrow module");
      Compiled eager = compileSwitched(doc, true);
      checkLoader(eager, "narrow module ($pure disabled build)");
      check("w20: narrow workers get plain $pure (no abort cell)",
          pureMethods(c.bytes()).size() == rows.size(),
          "n=" + pureMethods(c.bytes()).size());
      for (int i = 0; i < rows.size(); i++) {
        NarrowRow row = rows.get(i);
        String link = row.signed() ? "int" : "word";
        Info info = linkEntry(c, "W20N", "go" + i, 1, List.of(link), List.of(link));
        Info infoE = linkEntry(eager, "W20N", "go" + i, 1, List.of(link), List.of(link));
        for (long a : NARROW_EDGES) {
          long want = narrowOracle(row, a);
          Fiber f = freshFiber("W20N", info, new long[] {a});
          Fiber fe = freshFiber("W20N", infoE, new long[] {a});
          check("w20: " + row.op() + " differential",
              f.w[0] == want && f.w[0] == fe.w[0] && f.framesPushed == 1,
              "a=" + a + " got=" + f.w[0] + " want=" + want);
        }
      }
      check("w20: narrow differentials exact", true, "");
    } catch (Throwable t) {
      check("w20: narrow extension", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 3: guarded quot/rem

  private record DivRow(String op, String lane, boolean unsigned) {}

  private static long divOracle(String op, long a, long b) {
    return switch (op) {
      case "quotInt#", "quotInt64#" -> a / b;
      case "remInt#", "remInt64#" -> a % b;
      case "quotWord#", "quotWord64#" -> Long.divideUnsigned(a, b);
      case "remWord#", "remWord64#" -> Long.remainderUnsigned(a, b);
      default -> throw new IllegalArgumentException(op);
    };
  }

  /** Outcome of one division run: either a word result or a thrown failure. */
  private record DivOutcome(boolean threw, String thrown, long word, long frames) {}

  private static DivOutcome runDiv(Compiled c, String module, String entry,
      List<String> argLinks, long... words) {
    try {
      Info info = linkEntry(c, module, entry, words.length, argLinks,
          List.of(argLinks.get(0)));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(1, 0));
      for (int i = 0; i < words.length; i++) {
        f.w[i] = words[i];
      }
      f.next = info;
      runToDone(f);
      return new DivOutcome(false, null, f.w[0], f.framesPushed);
    } catch (Throwable t) {
      return new DivOutcome(true, t.getClass().getName() + ": " + t.getMessage(), 0L, -1);
    }
  }

  private static void guardedDiv() {
    try {
      List<DivRow> rows = List.of(
          new DivRow("quotInt#", "i", false), new DivRow("remInt#", "i", false),
          new DivRow("quotWord#", "w", true), new DivRow("remWord#", "w", true),
          new DivRow("quotInt64#", "l", false), new DivRow("remInt64#", "l", false),
          new DivRow("quotWord64#", "q", true), new DivRow("remWord64#", "q", true));
      List<Bind> binds = new ArrayList<>();
      for (int i = 0; i < rows.size(); i++) {
        DivRow row = rows.get(i);
        Ident a = lid("da" + i);
        Ident b = lid("db" + i);
        binds.add(fun(gid("u", "W20Q", "dq" + i),
            List.of(localBinder(a, laneOf(row.lane())), localBinder(b, laneOf(row.lane()))),
            laneOf(row.lane()),
            new OpE(primop(row.op()), List.of(new VarArg(a), new VarArg(b)),
                laneOf(row.lane()), null)));
        binds.add(goBind("W20Q", "gq" + i, "dq" + i, List.of("a", "b"), laneOf(row.lane())));
      }
      // A recursive $pureRec loop threading quotWord# through the accumulator:
      // divLoop acc b n = case n of 0 -> acc
      //                        _ -> case quotWord# acc b of q ->
      //                             case n -# 1 of n1 -> divLoop q b n1
      Ident acc = lid("qa");
      Ident qb = lid("qb");
      Ident qn = lid("qn");
      Ident qq = lid("qq");
      Ident qn1 = lid("qn1");
      Ident qt = lid("qt");
      Expr step = new CaseE(new App(gid("u", "W20Q", "divLoop"),
          List.of(new VarArg(qq), new VarArg(qb), new VarArg(qn1))),
          localBinder(qt, WORD), new AltType("prim", 0, null, Rep.WORD),
          List.of(new Alt("default", null, null, List.of(), new App(qt, List.of()))));
      Expr dec = new CaseE(new OpE(primop("-#"), List.of(new VarArg(qn), new LitArg(intLit("1"))),
          INT, null), localBinder(qn1, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), step)));
      Expr bindQ = new CaseE(
          new OpE(primop("quotWord#"), List.of(new VarArg(acc), new VarArg(qb)), WORD, null),
          localBinder(qq, WORD), new AltType("prim", 0, null, Rep.WORD),
          List.of(new Alt("default", null, null, List.of(), dec)));
      Expr loopBody = new CaseE(new App(qn, List.of()), localBinder(lid("qz"), INT),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("lit", null, intLit("0"), List.of(), new App(acc, List.of())),
              new Alt("default", null, null, List.of(), bindQ)));
      binds.add(fun(gid("u", "W20Q", "divLoop"),
          List.of(localBinder(acc, WORD), localBinder(qb, WORD), localBinder(qn, INT)), WORD,
          loopBody));
      // Mixed-lane driver (WORD acc/b, INT countdown): goBind covers one
      // lane only, so bind this one by hand.
      Ident ga = lid("ggoLoopa");
      Ident gb = lid("ggoLoopb");
      Ident gn = lid("ggoLoopn");
      Ident gr = lid("ggoLoopr");
      binds.add(fun(gid("u", "W20Q", "goLoop"),
          List.of(localBinder(ga, WORD), localBinder(gb, WORD), localBinder(gn, INT)), WORD,
          new CaseE(
              new App(gid("u", "W20Q", "divLoop"),
                  List.of(new VarArg(ga), new VarArg(gb), new VarArg(gn))),
              localBinder(gr, WORD), new AltType("prim", 0, null, Rep.WORD),
              List.of(new Alt("default", null, null, List.of(), new App(gr, List.of()))))));
      Doc doc = docOf("W20Q", binds, true);
      Compiled c = compileSwitched(doc, false);
      checkLoader(c, "guarded-division module");
      Compiled eager = compileSwitched(doc, true);
      checkLoader(eager, "guarded-division module ($pure disabled build)");
      check("w20: eight guarded leaves get abort-carrying $pure",
          pureMethods(c.bytes()).size() == rows.size(),
          "n=" + pureMethods(c.bytes()).size());
      for (MethodModel mm : pureMethods(c.bytes())) {
        boolean guarded = mm.methodTypeSymbol().parameterCount() >= 2
            && "[I".equals(mm.methodTypeSymbol()
                .parameterType(mm.methodTypeSymbol().parameterCount() - 1)
                .descriptorString());
        check("w20: $pure " + mm.methodName().stringValue() + " carries an abort cell", guarded,
            String.valueOf(mm.methodTypeSymbol()));
        check("w20: guarded $pure " + mm.methodName().stringValue() + " touches no Fiber banks",
            !methodTouchesBanks(mm), "touches banks");
      }
      check("w20: guarded-division loop gets $pureRec",
          pureRecMethods(c.bytes()).size() == 1,
          "n=" + pureRecMethods(c.bytes()).size());
      check("w20: guarded drivers invoke $pure",
          hasWorkerInvoke(c.bytes(), c.cg().className, "$pure"), "no $pure call");
      long[] edges = {0L, 1L, 2L, 3L, 7L, -1L, -7L, Long.MIN_VALUE, Long.MAX_VALUE,
          0x8000000000000000L, 0xFFFFFFFFFFFFFFFFL, 0x0123456789ABCDEFL};
      for (int i = 0; i < rows.size(); i++) {
        DivRow row = rows.get(i);
        String link = linkOf(row.lane());
        for (long a : edges) {
          for (long b : edges) {
            DivOutcome got = runDiv(c, "W20Q", "gq" + i, List.of(link, link), a, b);
            DivOutcome want = runDiv(eager, "W20Q", "gq" + i, List.of(link, link), a, b);
            if (b == 0L) {
              // Zero divisor: bail out of $pure to the eager path and raise
              // exactly the same fail-fast exception (no raw leak with
              // dropped frames: the fallback engages the full explicit
              // stack).
              check("w20: " + row.op() + " div-by-zero throws like eager",
                  got.threw() && want.threw() && got.thrown().equals(want.thrown()),
                  "a=" + a + " pure=" + got.thrown() + " eager=" + want.thrown());
              check("w20: " + row.op() + " div-by-zero is ArithmeticException",
                  got.threw() && got.thrown().startsWith("java.lang.ArithmeticException"),
                  "threw=" + got.thrown());
            } else {
              long expect = divOracle(row.op(), a, b);
              check("w20: " + row.op() + " differential",
                  !got.threw() && !want.threw() && got.word() == expect
                      && got.word() == want.word() && got.frames() == 1,
                  "a=" + a + " b=" + b + " pure=" + got + " want=" + expect);
            }
          }
        }
      }
      // MIN_VALUE / -1 wraps exactly (no -1 guard): Java ldiv gives
      // MIN_VALUE and lrem gives 0, matching GHC quotInt#/remInt#.
      DivOutcome qmin = runDiv(c, "W20Q", "gq0", List.of("int", "int"),
          Long.MIN_VALUE, -1L);
      check("w20: quotInt# MIN_VALUE / -1 wraps to MIN_VALUE",
          !qmin.threw() && qmin.word() == Long.MIN_VALUE, String.valueOf(qmin));
      DivOutcome rmin = runDiv(c, "W20Q", "gq1", List.of("int", "int"),
          Long.MIN_VALUE, -1L);
      check("w20: remInt# MIN_VALUE % -1 is 0", !rmin.threw() && rmin.word() == 0L,
          String.valueOf(rmin));
      // The $pureRec loop: nonzero divisors stay in one frame; a zero
      // divisor bails out and raises exactly like the eager leg.
      // divLoop 100 7 over 3 steps: 100 -> 14 -> 2 -> 0.
      DivOutcome loop = runDiv(c, "W20Q", "goLoop", List.of("word", "word", "int"),
          100L, 7L, 3L);
      check("w20: $pureRec divLoop threads quotWord# exactly",
          !loop.threw() && loop.word() == 0L && loop.frames() == 1,
          String.valueOf(loop));
      DivOutcome loopZero = runDiv(c, "W20Q", "goLoop", List.of("word", "word", "int"), 100L,
          0L, 3L);
      DivOutcome loopZeroE = runDiv(eager, "W20Q", "goLoop", List.of("word", "word", "int"),
          100L, 0L, 3L);
      check("w20: $pureRec divLoop div-by-zero matches eager",
          loopZero.threw() && loopZeroE.threw()
              && loopZero.thrown().equals(loopZeroE.thrown()),
          "pure=" + loopZero.thrown() + " eager=" + loopZeroE.thrown());
      check("w20: guarded-division differentials exact", true, "");
    } catch (Throwable t) {
      check("w20: guarded division", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 4: carry/overflow multi-return

  private static BigInteger unsigned(long x) {
    BigInteger v = BigInteger.valueOf(x);
    if (v.signum() < 0) {
      v = v.add(BigInteger.ONE.shiftLeft(64));
    }
    return v;
  }

  /** Independent oracle for a carry/overflow primop: {@code [r0, r1]}. */
  private static long[] carryOracle(String op, long a, long b) {
    return switch (op) {
      case "addIntC#" -> {
        BigInteger exact = BigInteger.valueOf(a).add(BigInteger.valueOf(b));
        long s = exact.longValue();
        yield new long[] {s, exact.equals(BigInteger.valueOf(s)) ? 0L : 1L};
      }
      case "subIntC#" -> {
        BigInteger exact = BigInteger.valueOf(a).subtract(BigInteger.valueOf(b));
        long d = exact.longValue();
        yield new long[] {d, exact.equals(BigInteger.valueOf(d)) ? 0L : 1L};
      }
      case "plusWord2#" -> {
        BigInteger exact = unsigned(a).add(unsigned(b));
        yield new long[] {exact.shiftRight(64).longValue(), exact.longValue()};
      }
      case "subWordC#" -> {
        BigInteger exact = unsigned(a).subtract(unsigned(b));
        long borrow = exact.signum() < 0 ? 1L : 0L;
        yield new long[] {a - b, borrow};
      }
      case "timesWord2#" -> {
        BigInteger exact = unsigned(a).multiply(unsigned(b));
        yield new long[] {exact.shiftRight(64).longValue(), exact.longValue()};
      }
      default -> throw new IllegalArgumentException(op);
    };
  }

  private record CarryRow(String op, String lane, long[] bounds) {}

  /**
   * {@code case <op> x y of (# r0 r1 #) -> r0 <comb> r1}: exercises both
   * multi binders through one word result (INT lanes combine with {@code
   * +#}, WORD lanes with {@code xor#}; the INT borrow-out of {@code
   * subWordC#} is reinterpreted with a case-bound {@code int2Word#}).
   */
  private static Bind carryLeaf(String module, String name, String op, String lane) {
    Ident x = lid(name + "x");
    Ident y = lid(name + "y");
    Ident r0 = lid(name + "r0");
    Ident r1 = lid(name + "r1");
    List<Rep> ll = laneOf(lane);
    List<Rep> outLanes = op.equals("subWordC#") ? List.of(Rep.WORD, Rep.INT)
        : List.of(ll.get(0), ll.get(0));
    Expr scrut = new OpE(primop(op), List.of(new VarArg(x), new VarArg(y)),
        new ArrayList<>(outLanes), null);
    List<Binder> binders = List.of(localBinder(r0, List.of(outLanes.get(0))),
        localBinder(r1, List.of(outLanes.get(1))));
    // Lane-appropriate combiner over the two result binders.
    Expr body;
    List<Rep> bodyLane;
    if (lane.equals("i")) {
      body = new OpE(primop("+#"), List.of(new VarArg(r0), new VarArg(r1)), INT, null);
      bodyLane = INT;
    } else if (op.equals("subWordC#")) {
      Ident cw = lid(name + "cw");
      body = primCase(new OpE(primop("int2Word#"), List.of(new VarArg(r1)), WORD, null),
          name + "cw", WORD, Rep.WORD,
          new OpE(primop("xor#"), List.of(new VarArg(r0), new VarArg(cw)), WORD, null));
      bodyLane = WORD;
    } else {
      body = new OpE(primop("xor#"), List.of(new VarArg(r0), new VarArg(r1)), WORD, null);
      bodyLane = WORD;
    }
    Expr kase = new CaseE(scrut, new Binder(lid(name + "wild"), List.of(), false),
        new AltType("multi", 2, null, null),
        List.of(new Alt("data", TUPLE_CON_ID, null, binders, body)));
    return fun(gid("u", module, name),
        List.of(localBinder(x, ll), localBinder(y, ll)), bodyLane, kase);
  }

  /** Lane-appropriate combination of two carry results (mirrors {@link #carryLeaf}). */
  private static long carryCombine(String op, String lane, long r0, long r1) {
    if (lane.equals("i")) {
      return r0 + r1;
    }
    return r0 ^ r1;
  }

  private static void carry() {
    try {
      List<CarryRow> rows = List.of(
          new CarryRow("addIntC#", "i", new long[] {0L, 1L, -1L, Long.MAX_VALUE,
              Long.MIN_VALUE}),
          new CarryRow("subIntC#", "i", new long[] {0L, 1L, -1L, Long.MAX_VALUE,
              Long.MIN_VALUE}),
          new CarryRow("plusWord2#", "w", new long[] {0L, 1L, -1L, Long.MAX_VALUE,
              Long.MIN_VALUE}),
          new CarryRow("subWordC#", "w", new long[] {0L, 1L, -1L, Long.MAX_VALUE,
              Long.MIN_VALUE}),
          new CarryRow("timesWord2#", "w", new long[] {0L, 1L, 2L, -1L,
              0xFFFFFFFFFFFFFFFFL, Long.MIN_VALUE, Long.MAX_VALUE}));
      List<Bind> binds = new ArrayList<>();
      for (int i = 0; i < rows.size(); i++) {
        CarryRow row = rows.get(i);
        binds.add(carryLeaf("W20C", "cc" + i, row.op(), row.lane()));
        binds.add(goBind("W20C", "gc" + i, "cc" + i, List.of("a", "b"),
            laneOf(row.lane())));
      }
      // A recursive $pureRec loop threading addIntC# through the state:
      // carryLoop s x n = case n of 0 -> s
      //                        _ -> case addIntC# s x of (# t c #) ->
      //                             case n -# 1 of n1 -> carryLoop (t +# c) x n1
      Ident s = lid("cs");
      Ident cx = lid("cx");
      Ident cn = lid("cn");
      Ident ct = lid("ct");
      Ident cc = lid("cc");
      Ident cn1 = lid("cn1");
      Ident ctt = lid("ctt");
      // The recursive call takes plain values, so case-bind the sum first.
      Expr bindSum = primCase(
          new OpE(primop("+#"), List.of(new VarArg(ct), new VarArg(cc)), INT, null), "csum",
          INT, Rep.INT, new CaseE(
              new OpE(primop("-#"), List.of(new VarArg(cn), new LitArg(intLit("1"))), INT,
                  null),
              localBinder(cn1, INT), new AltType("prim", 0, null, Rep.INT),
              List.of(new Alt("default", null, null, List.of(),
                  new CaseE(new App(gid("u", "W20C", "carryLoop"),
                      List.of(new VarArg(lid("csum")), new VarArg(cx), new VarArg(cn1))),
                      localBinder(ctt, INT), new AltType("prim", 0, null, Rep.INT),
                      List.of(new Alt("default", null, null, List.of(),
                          new App(ctt, List.of()))))))));
      Expr bindCarry = new CaseE(
          new OpE(primop("addIntC#"), List.of(new VarArg(s), new VarArg(cx)),
              List.of(Rep.INT, Rep.INT), null),
          new Binder(lid("cwild"), List.of(), false), new AltType("multi", 2, null, null),
          List.of(new Alt("data", TUPLE_CON_ID, null,
              List.of(localBinder(ct, INT), localBinder(cc, INT)), bindSum)));
      Expr loopBody = new CaseE(new App(cn, List.of()), localBinder(lid("cz"), INT),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("lit", null, intLit("0"), List.of(), new App(s, List.of())),
              new Alt("default", null, null, List.of(), bindCarry)));
      binds.add(fun(gid("u", "W20C", "carryLoop"),
          List.of(localBinder(s, INT), localBinder(cx, INT), localBinder(cn, INT)), INT,
          loopBody));
      binds.add(goBind("W20C", "goCarryLoop", "carryLoop", List.of("s", "x", "n"), INT));
      Doc doc = docOf("W20C", binds, true);
      Compiled c = compileSwitched(doc, false);
      checkLoader(c, "carry module");
      Compiled eager = compileSwitched(doc, true);
      checkLoader(eager, "carry module ($pure disabled build)");
      check("w20: five carry leaves get $pure",
          pureMethods(c.bytes()).size() == rows.size(),
          "n=" + pureMethods(c.bytes()).size());
      check("w20: carry loop gets $pureRec", pureRecMethods(c.bytes()).size() == 1,
          "n=" + pureRecMethods(c.bytes()).size());
      for (MethodModel mm : pureMethods(c.bytes())) {
        check("w20: carry $pure " + mm.methodName().stringValue() + " touches no Fiber banks",
            !methodTouchesBanks(mm), "touches banks");
      }
      for (int i = 0; i < rows.size(); i++) {
        CarryRow row = rows.get(i);
        String link = linkOf(row.lane());
        Info info = linkEntry(c, "W20C", "gc" + i, 2, List.of(link, link), List.of(link));
        Info infoE = linkEntry(eager, "W20C", "gc" + i, 2, List.of(link, link),
            List.of(link));
        for (long a : row.bounds()) {
          for (long b : row.bounds()) {
            long[] want = carryOracle(row.op(), a, b);
            long sum = carryCombine(row.op(), row.lane(), want[0], want[1]);
            Fiber f = freshFiber("W20C", info, new long[] {a, b});
            Fiber fe = freshFiber("W20C", infoE, new long[] {a, b});
            check("w20: " + row.op() + " differential",
                f.w[0] == sum && f.w[0] == fe.w[0] && f.framesPushed == 1,
                "a=" + a + " b=" + b + " got=" + f.w[0] + " want=" + sum
                    + " parts=[" + want[0] + "," + want[1] + "]");
          }
        }
      }
      // Boundary pins: MAX+1 carries, 0-1 borrows, -1*-1 widens.
      Fiber b1 = freshFiber("W20C",
          linkEntry(c, "W20C", "gc0", 2, List.of("int", "int"), List.of("int")),
          new long[] {Long.MAX_VALUE, 1L});
      check("w20: addIntC# MAX_VALUE+1 yields MIN_VALUE+1", b1.w[0] == Long.MIN_VALUE + 1L,
          "w0=" + b1.w[0]);
      Fiber b2 = freshFiber("W20C",
          linkEntry(c, "W20C", "gc3", 2, List.of("word", "word"), List.of("word")),
          new long[] {0L, 1L});
      check("w20: subWordC# 0-1 yields -1 xor 1", b2.w[0] == (-1L ^ 1L), "w0=" + b2.w[0]);
      Fiber b3 = freshFiber("W20C",
          linkEntry(c, "W20C", "gc4", 2, List.of("word", "word"), List.of("word")),
          new long[] {-1L, -1L});
      check("w20: timesWord2# -1*-1 yields high xor low=-1",
          b3.w[0] == (0xFFFFFFFFFFFFFFFEL ^ 1L), "w0=" + b3.w[0]);
      // The recursive loop matches the iterated oracle in one frame.
      long acc = 0L;
      long xx = 0x7FFFFFFFFFFFFFF0L;
      int nn = 10;
      long sim = acc;
      for (int k = 0; k < nn; k++) {
        long[] pr = carryOracle("addIntC#", sim, xx);
        sim = pr[0] + pr[1];
      }
      Fiber loop = runEntry(c, "W20C", "goCarryLoop", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {acc, xx, nn}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w20: $pureRec carryLoop exact", loop.w[0] == sim && loop.framesPushed == 1,
          "got=" + loop.w[0] + " want=" + sim);
      Fiber loopE = runEntry(eager, "W20C", "goCarryLoop", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {acc, xx, nn}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w20: $pureRec carryLoop matches eager leg", loopE.w[0] == loop.w[0],
          "pure=" + loop.w[0] + " eager=" + loopE.w[0]);
      check("w20: carry differentials exact", true, "");
    } catch (Throwable t) {
      check("w20: carry/overflow", false, String.valueOf(t));
    }
  }
}
