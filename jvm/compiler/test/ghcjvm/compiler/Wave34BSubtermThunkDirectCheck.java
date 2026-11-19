// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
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
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * Wave 34B Gate-1: structural-subterm speculative pure-thunk elision in
 * {@code $jvmDirect} workers.
 *
 * <p>A multi-way tree fold whose right-subtree recursion sits behind a
 * zero-argument {@code updatable} thunk used to be refused outright (the
 * thunk is not a separate worker, and the old purity walk rejected every
 * non-lifted closure binding). The W34B gate admits exactly the
 * binary/multi-way shape: the thunk body must call a fellow worker on a
 * dominated case subterm while the let body calls a fellow worker on a
 * <em>distinct</em> dominated subterm. Linear spines ({@code ++},
 * {@code map}) and scalar generators are still refused: the former has no
 * sibling call in the let body, the latter has no subterms at all.
 *
 * <p>At runtime the admitted thunk evaluates inline inside the worker
 * (non-tail, so it consumes {@code depth - 1} and propagates the abort
 * flag), settles WHNF, and binds a local. An unevaluated thunk peeks null
 * and aborts to the unchanged lazy STG body, preserving exact Haskell
 * non-strictness.
 */
public final class Wave34BSubtermThunkDirectCheck {
  private Wave34BSubtermThunkDirectCheck() {}

  private static int checks = 0;
  private static final List<String> failures = new ArrayList<>();

  private static void check(boolean cond, String name) {
    checks++;
    if (!cond) {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void ok(String name) {
    checks++;
  }

  private static void fail(String name, String detail) {
    checks++;
    failures.add(name + " :: " + detail);
    System.out.println("FAIL " + name + " :: " + detail);
  }

  public static void main(String[] args) throws Exception {
    syntheticFoldInorder();
    if (!failures.isEmpty()) {
      throw report();
    }
    negativeGuards();
    if (!failures.isEmpty()) {
      throw report();
    }
    realRbTreeMapFixture();
    if (!failures.isEmpty()) {
      throw report();
    }
    System.out.println("ok wave34b-checks=" + checks);
  }

  private static AssertionError report() {
    return new AssertionError("wave34b failures=" + failures.size()
        + " checks=" + checks + " :: " + String.join("; ", failures));
  }

  // ------------------------------------------------------------ JSTG harness

  private static final String M = "TreeFold";
  private static final String U = "u";

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", U);
    return new Ident(Json.render(m), "binding", U, M, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", U);
    return new Ident(Json.render(m), "binding", U, null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", U);
    return new Ident(Json.render(m), "constructor", U, M, "d", name, null, -1);
  }

  private static Ident ihashIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", "I#");
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", "I#", null, -1);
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

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType alg() {
    return new AltType("alg", 0, null, null);
  }

  private record Ctors(Ident e, Ident t, Ident nil, Ident cons, Ident ihash,
      Map<String, Constructor> table) {}

  private static Ctors ctors() {
    Ident e = conIdent("E");
    Ident t = conIdent("T");
    Ident nil = conIdent("Nil");
    Ident cons = conIdent("Cons");
    Ident ihash = ihashIdent();
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(e.key(), new Constructor(e, null, 0, 0, List.of(), null));
    table.put(t.key(),
        new Constructor(t, null, 1, 3, List.of(Rep.LIFTED, Rep.INT, Rep.LIFTED), null));
    table.put(nil.key(), new Constructor(nil, null, 0, 0, List.of(), null));
    table.put(cons.key(),
        new Constructor(cons, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    table.put(ihash.key(), new Constructor(ihash, null, 1, 1, List.of(Rep.INT), null));
    return new Ctors(e, t, nil, cons, ihash, table);
  }

  private static Doc docOf(List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc(U, M, List.of(), List.of(new BindGroup(true, binds)), ctors, Map.of(),
        Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  private record Verdicts(Map<String, Closure> topFns, Map<String, Closure> allRhs,
      Map<String, PureWorkerLowering.Verdict> pure, java.util.Set<String> pureCalled,
      Map<String, JvmDirectWorkerLowering.Verdict> direct) {}

  private static Verdicts verdictsOf(Doc doc, List<Bind> binds) {
    Map<String, Closure> topFns = new LinkedHashMap<>();
    Map<String, Closure> allRhs = new LinkedHashMap<>();
    for (Bind b : binds) {
      if (b.rhs() instanceof Closure cl) {
        allRhs.put(b.binder().id().key(), cl);
        topFns.put(b.binder().id().key(), cl);
      }
    }
    Map<String, PureWorkerLowering.Verdict> pure =
        PureWorkerLowering.analyze(topFns, allRhs, key -> {
          Constructor kc = doc.constructors().get(key);
          return kc == null ? null : kc.fieldReps();
        }, k -> false);
    java.util.Set<String> pureCalled = PureWorkerLowering.calledKeys(allRhs, topFns);
    java.util.Map<String, Rep> staticRefs = new java.util.LinkedHashMap<>();
    for (Bind b : binds) {
      java.util.List<Rep> breps = b.binder().reps();
      if (breps == null || breps.size() != 1 || breps.get(0) != Rep.LIFTED) {
        continue;
      }
      if (b.rhs() instanceof ConRhs
          || (b.rhs() instanceof Closure cl && cl.args().isEmpty())) {
        staticRefs.put(b.binder().id().key(), Rep.LIFTED);
      }
    }
    JvmDirectWorkerLowering.Analysis analysis =
        JvmDirectWorkerLowering.analyze(topFns, allRhs, key -> {
          Constructor kc = doc.constructors().get(key);
          return kc == null ? null : kc.fieldReps();
        }, key -> {
          Constructor kc = doc.constructors().get(key);
          return kc != null && "tuple".equals(kc.unboxed());
        }, k -> false,
            k -> pure.getOrDefault(k, PureWorkerLowering.Verdict.NONE).pureRec(),
            pure, pureCalled, staticRefs);
    return new Verdicts(topFns, allRhs, pure, pureCalled, analysis.verdicts());
  }

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(M, entry, arity, argReps, resultReps);
  }

  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " raised=" + f.raised + " uncaught=" + f.uncaught());
    }
    return yields;
  }

  private record Run(long wordResult, Object refResult, long framesPushed, int yields) {}

  private static Run runEntryOn(Fiber f, Compiled c, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs)
      throws Exception {
    Info info = linkEntry(c, entry, arity, argReps, resultReps);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && !resultReps.get(0).equals("lifted");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int k = 0; k < words.length; k++) {
      f.w[k] = words[k];
    }
    for (int k = 0; k < refs.length; k++) {
      f.r[k] = refs[k];
    }
    f.next = info;
    int yields = runToDone(f);
    return new Run(f.w[0], f.r[0], f.framesPushed, yields);
  }

  private static Run runEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps, long[] words, Object[] refs) throws Exception {
    return runEntryOn(new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false), c, entry, arity, argReps,
        resultReps, words, refs);
  }

  private static List<MethodModel> jvmDirectMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$jvmDirect")) {
        out.add(m);
      }
    }
    return out;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      String internal = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      Loader.check(internal, internal, c.bytes());
      check(true, "w34b: " + what + " passes Loader.check");
    } catch (Loader.Rejected rej) {
      fail("w34b: " + what + " passes Loader.check", String.valueOf(rej));
    } catch (Exception e) {
      fail("w34b: " + what + " passes Loader.check", String.valueOf(e));
    }
  }

  // ------------------------------------------- synthetic Tree fold module

  private record FoldIds(Ident fold, Ident runFold, Ident descFirst2) {}

  private static FoldIds foldIds() {
    return new FoldIds(gid("foldInorder"), gid("runFold"), gid("descFirst2"));
  }

  /**
   * {@code foldInorder(acc, ds)} with the exact W34B shape: the
   * right-subtree recursion sits behind a zero-argument {@code updatable}
   * thunk, the middle builds {@code I#(x) : sat}, and the tail call folds
   * the left subtree.
   */
  private static Bind foldBind(FoldIds id, Ctors ct) {
    Ident acc = lid("acc");
    Ident ds = lid("ds");
    Ident l = lid("l");
    Ident x = lid("x");
    Ident r = lid("r");
    Ident sat = lid("satR");
    Ident hd = lid("hdC");
    Ident tl = lid("tlC");
    // satR = foldInorder(acc, r): the speculative right-subtree thunk.
    Closure satCl = new Closure("updatable", "current", List.of(acc, r), List.of(),
        new App(id.fold(), List.of(new VarArg(acc), new VarArg(r))), LIFTED, false);
    Expr tailCall = new App(id.fold(), List.of(new VarArg(tl), new VarArg(l)));
    Expr tArm = new LetE(false, false,
        List.of(new Bind(localBinder(sat, LIFTED), satCl)),
        new LetE(false, false, List.of(new Bind(localBinder(hd, LIFTED),
            new ConRhs("current", ct.ihash(), List.of(new VarArg(x)), List.of()))),
            new LetE(false, false, List.of(new Bind(localBinder(tl, LIFTED),
                new ConRhs("current", ct.cons(),
                    List.of(new VarArg(hd), new VarArg(sat)), List.of()))),
                tailCall)));
    Expr body = new CaseE(new App(ds, List.of()), localBinder(lid("wild"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.e(), null, List.of(), new App(acc, List.of())),
            new Alt("data", ct.t(), null,
                List.of(localBinder(l, LIFTED), localBinder(x, INT), localBinder(r, LIFTED)),
                tArm)));
    return fun(id.fold(), List.of(localBinder(acc, LIFTED), localBinder(ds, LIFTED)), LIFTED,
        body);
  }

  private static Bind runFoldBind(FoldIds id, Ctors ct) {
    Ident t = lid("t");
    Ident n = lid("nilC");
    return fun(id.runFold(), List.of(localBinder(t, LIFTED)), LIFTED,
        new LetE(false, false,
            List.of(new Bind(localBinder(n, LIFTED),
                new ConRhs("current", ct.nil(), List.of(), List.of()))),
            new App(id.fold(), List.of(new VarArg(n), new VarArg(t)))));
  }

  /**
   * Short-circuiting descendant-pair consumer: forces at most the first
   * two list elements and answers whether they descend. On
   * {@code [1, 2, ...]} it returns {@code False} without touching the
   * remainder of the spine.
   */
  private static Bind descFirst2Bind(FoldIds id, Ctors ct) {
    Ident t = lid("t");
    Ident h = lid("h1");
    Ident hs = lid("hs1");
    Ident xi = lid("xi");
    Ident xv = lid("xv");
    Ident h2 = lid("h2");
    Ident hs2 = lid("hs2");
    Ident yi = lid("yi");
    Ident yv = lid("yv");
    Expr cmp = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(xv), new VarArg(yv)), INT, null),
        localBinder(lid("c"), INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    Expr unboxY = new CaseE(new App(yi, List.of()), localBinder(lid("yb"), LIFTED), alg(),
        List.of(new Alt("data", ct.ihash(), null, List.of(localBinder(yv, INT)), cmp)));
    Expr innerCons = new CaseE(new App(hs, List.of()), localBinder(h2, LIFTED), alg(),
        List.of(
            new Alt("data", ct.nil(), null, List.of(), new LitE(intLit("1"))),
            new Alt("data", ct.cons(), null,
                List.of(localBinder(yi, LIFTED), localBinder(hs2, LIFTED)), unboxY)));
    Expr unboxX = new CaseE(new App(xi, List.of()), localBinder(lid("xb"), LIFTED), alg(),
        List.of(new Alt("data", ct.ihash(), null, List.of(localBinder(xv, INT)), innerCons)));
    // The empty-accumulator argument is a let-bound Nil (args are simple).
    Ident n = lid("nilD");
    Expr call = new LetE(false, false,
        List.of(new Bind(localBinder(n, LIFTED),
            new ConRhs("current", ct.nil(), List.of(), List.of()))),
        new CaseE(
            new App(id.fold(), List.of(new VarArg(n), new VarArg(t))),
            localBinder(h, LIFTED), alg(),
            List.of(
                new Alt("data", ct.nil(), null, List.of(), new LitE(intLit("1"))),
                new Alt("data", ct.cons(), null,
                    List.of(localBinder(xi, LIFTED), localBinder(hs, LIFTED)), unboxX))));
    return fun(id.descFirst2(), List.of(localBinder(t, LIFTED)), INT, call);
  }

  private static List<Bind> foldModuleBinds(FoldIds id, Ctors ct) {
    return List.of(foldBind(id, ct), runFoldBind(id, ct), descFirst2Bind(id, ct));
  }

  // -------------------------------------------- Test 1: execution oracles

  private static Info eInfo() {
    return Info.constructor(M + ":E", 0, new byte[0]);
  }

  private static Info tInfo() {
    return Info.constructor(M + ":T", 1,
        new byte[] {Abi.REP_REF, Abi.REP_WORD, Abi.REP_REF});
  }

  private static Info nilInfo() {
    return Info.constructor(M + ":Nil", 0, new byte[0]);
  }

  private static Info consInfo() {
    return Info.constructor(M + ":Cons", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Object eLeaf() {
    return Con.make(eInfo(), new long[0], new Object[0]);
  }

  private static Object tNode(Object left, long payload, Object right) {
    return Con.make(tInfo(), new long[] {payload}, new Object[] {left, right});
  }

  /** Balanced tree over {@code [lo, hi]} (depth {@code <= 10} for 1023 nodes). */
  private static Object buildBalanced(long lo, long hi) {
    if (lo > hi) {
      return eLeaf();
    }
    long mid = lo + (hi - lo) / 2;
    return tNode(buildBalanced(lo, mid - 1), mid, buildBalanced(mid + 1, hi));
  }

  /** Decode a {@code Cons}/{@code I#} spine into payloads. */
  private static List<Long> decodeList(Object list) {
    List<Long> out = new ArrayList<>();
    Object cur = list;
    while (true) {
      if (!(cur instanceof Con c)) {
        throw new IllegalStateException("list spine holds a thunk: " + cur);
      }
      if (c.tag() == 0) {
        return out;
      }
      if (c.tag() != 1) {
        throw new IllegalStateException("bad list tag " + c.tag());
      }
      Object head = c.ref(0);
      if (!(head instanceof Con hc) || hc.tag() != 1) {
        throw new IllegalStateException("bad list head " + head);
      }
      out.add(hc.word(0));
      cur = c.ref(1);
    }
  }

  private static Compiled compiledFoldDisabled() throws Exception {
    String prev = System.getProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY);
    System.setProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY, "false");
    try {
      FoldIds id = foldIds();
      Ctors ct = ctors();
      return compileDoc(docOf(foldModuleBinds(id, ct), ct.table()));
    } finally {
      if (prev == null) {
        System.clearProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY);
      } else {
        System.setProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY, prev);
      }
    }
  }

  private static void syntheticFoldInorder() {
    try {
      FoldIds id = foldIds();
      Ctors ct = ctors();
      List<Bind> binds = foldModuleBinds(id, ct);
      Doc doc = docOf(binds, ct.table());

      // Admission: foldInorder is a $jvmDirect worker; drivers stay eager.
      Verdicts v = verdictsOf(doc, binds);
      check(v.direct().getOrDefault(id.fold().key(),
          JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
          "w34b: foldInorder admitted to $jvmDirect");
      check(!v.direct().getOrDefault(id.runFold().key(),
          JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
          "w34b: runFold driver stays eager");
      check(!v.direct().getOrDefault(id.descFirst2().key(),
          JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
          "w34b: descFirst2 consumer stays eager");

      Compiled c = compileDoc(doc);
      checkLoader(c, "w34b fold module");
      List<MethodModel> workers;
      try {
        workers = jvmDirectMethods(c.bytes());
      } catch (Exception e) {
        fail("w34b: fold module has $jvmDirect worker", String.valueOf(e));
        return;
      }
      check(workers.size() == 1, "w34b: exactly one $jvmDirect worker");
      boolean touchesBanks = false;
      boolean peeksWhnf = false;
      for (MethodModel m : workers) {
        if (m.code().isEmpty()) {
          continue;
        }
        for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
          if (el instanceof FieldInstruction fi
              && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
            String n = fi.field().name().stringValue();
            if (n.equals("w") || n.equals("r") || n.equals("ws") || n.equals("rs")) {
              touchesBanks = true;
            }
          }
          if (el instanceof InvokeInstruction inv
              && inv.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")
              && inv.method().name().stringValue().equals("unwrapWhnf")) {
            peeksWhnf = true;
          }
        }
      }
      check(!touchesBanks, "w34b: fold worker touches no explicit-stack banks");
      check(peeksWhnf, "w34b: fold worker peeks WHNF");

      // (1a) Finite balanced tree: 1023 nodes, exact inorder, committed.
      Object tree = buildBalanced(1, 1023);
      Fiber fast = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
      Run got = runEntryOn(fast, c, "runFold", 1, List.of("lifted"), List.of("lifted"),
          new long[0], new Object[] {tree});
      List<Long> order = null;
      try {
        order = decodeList(got.refResult);
      } catch (Exception e) {
        fail("w34b: foldInorder decodes", String.valueOf(e));
      }
      List<Long> want = new ArrayList<>();
      for (long k = 1; k <= 1023; k++) {
        want.add(k);
      }
      check(order != null && order.equals(want), "w34b: foldInorder exact [1..1023]");
      check(!fast.jvmDirectAbort, "w34b: foldInorder committed without abort");
      Compiled slow = compiledFoldDisabled();
      Run base = runEntry(slow, "runFold", 1, List.of("lifted"), List.of("lifted"),
          new long[0], new Object[] {tree});
      check(base.refResult instanceof Con, "w34b: eager baseline builds a list");
      check(got.framesPushed <= Math.max(2, base.framesPushed / 10),
          "w34b: fold runs through $jvmDirect (>90% pushInfo cut)");

      // (1b) Lazy partial tree: short-circuiting consumer stops on the
      // left spine without forcing the bottom thunk.
      Object leftSpine = tNode(tNode(tNode(eLeaf(), 1, eLeaf()), 2, tNode(eLeaf(), 5, eLeaf())),
          10, bottomThunk());
      bottomForced = 0;
      Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
      Run desc = runEntryOn(probe, c, "descFirst2", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {leftSpine});
      check(desc.wordResult == 0, "w34b: descFirst2 answers False on [1, 2, ...]");
      check(!probe.jvmDirectAbort, "w34b: descFirst2 fallback settled without abort");
      check(bottomForced == 0, "w34b: bottom thunk never forced");
    } catch (Throwable t) {
      fail("w34b: synthetic fold runs", String.valueOf(t));
    }
  }

  // --------------------------------------- Test 1b: unevaluated bottom

  private static int bottomForced = 0;

  private static final class BottomCode extends Code {
    final Info self = Info.thunk(this, 0, "w34BBottom");

    @Override
    public int run(int label, Fiber f) {
      bottomForced++;
      throw new AssertionError("w34B: bottom thunk forced");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk bottomThunk() {
    return new Thunk(new BottomCode().self, new long[0], new Object[0]);
  }

  // --------------------------------- Test 2: negative churn guards

  /**
   * Linear counter generator: the only recursion sits behind a thunk, but
   * there are no algebraic subterms at all, so the gate must refuse.
   */
  private static void negativeGuards() {
    try {
      Ctors ct = ctors();
      // (2a) go(x) = case x +# 1# of dm -> let sat = go(dm) in I#(x) : sat
      Ident go = gid("go");
      Ident x = lid("gx");
      Ident dm = lid("gdm");
      Ident sat = lid("gsat");
      Ident hd = lid("ghd");
      Closure goSat = new Closure("updatable", "current", List.of(dm), List.of(),
          new App(go, List.of(new VarArg(dm))), LIFTED, false);
      Expr goTail = new ConE(ct.cons(), List.of(new VarArg(hd), new VarArg(sat)),
          List.of(LIFTED, LIFTED));
      Expr goBody = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null),
          localBinder(dm, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(),
              new LetE(false, false, List.of(new Bind(localBinder(sat, LIFTED), goSat)),
                  new LetE(false, false,
                      List.of(new Bind(localBinder(hd, LIFTED),
                          new ConRhs("current", ct.ihash(), List.of(new VarArg(x)),
                              List.of()))),
                      goTail)))));
      Bind goBind = fun(go, List.of(localBinder(x, INT)), LIFTED, goBody);
      Doc goDoc = docOf(List.of(goBind), ct.table());
      Verdicts goV = verdictsOf(goDoc, List.of(goBind));
      check(!goV.direct().getOrDefault(go.key(),
          JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
          "w34b: linear generator go refused");
      Compiled goC = compileDoc(goDoc);
      checkLoader(goC, "w34b go module");
      check(jvmDirectMethods(goC.bytes()).isEmpty(),
          "w34b: go module emits no $jvmDirect worker");

      // (2b) append(xs, ys): single-subterm linear spine; the let body
      // holds no sibling call, so the gate must refuse.
      Ident append = gid("append");
      Ident xs = lid("axs");
      Ident ys = lid("ays");
      Ident h = lid("ah");
      Ident tl = lid("at");
      Ident asat = lid("asat");
      Closure appSat = new Closure("updatable", "current", List.of(tl, ys), List.of(),
          new App(append, List.of(new VarArg(tl), new VarArg(ys))), LIFTED, false);
      Expr appBody = new CaseE(new App(xs, List.of()), localBinder(lid("awild"), LIFTED),
          alg(),
          List.of(
              new Alt("data", ct.nil(), null, List.of(), new App(ys, List.of())),
              new Alt("data", ct.cons(), null,
                  List.of(localBinder(h, LIFTED), localBinder(tl, LIFTED)),
                  new LetE(false, false,
                      List.of(new Bind(localBinder(asat, LIFTED), appSat)),
                      new ConE(ct.cons(), List.of(new VarArg(h), new VarArg(asat)),
                          List.of(LIFTED, LIFTED))))));
      Bind appBind = fun(append,
          List.of(localBinder(xs, LIFTED), localBinder(ys, LIFTED)), LIFTED, appBody);
      Doc appDoc = docOf(List.of(appBind), ct.table());
      Verdicts appV = verdictsOf(appDoc, List.of(appBind));
      check(!appV.direct().getOrDefault(append.key(),
          JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
          "w34b: linear append refused");
      Compiled appC = compileDoc(appDoc);
      checkLoader(appC, "w34b append module");
      check(jvmDirectMethods(appC.bytes()).isEmpty(),
          "w34b: append module emits no $jvmDirect worker");
    } catch (Throwable t) {
      fail("w34b: negative guards run", String.valueOf(t));
    }
  }

  // --------------------------------- Test 3: real -O2 fixture

  private static Path bootDocsDir = null;

  private static Path firstExisting(String... names) {
    for (String n : names) {
      Path p = Paths.get(n);
      if (Files.exists(p)) {
        return p;
      }
    }
    return null;
  }

  private static void realRbTreeMapFixture() throws Exception {
    bootDocsDir = firstExisting(".build/boot-archive/docs",
        "../../.build/boot-archive/docs");
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir),
        "w34b.boot-docs-present");
    Path fixtureMain = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map/Main.jstg.json",
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map"
            + "/Main.jstg.json");
    Path harnessPath = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map/BenchmarkHarness.jstg.json",
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map"
            + "/BenchmarkHarness.jstg.json");
    if (fixtureMain == null || harnessPath == null) {
      System.out.println("info w34b.rb-tree-map-fixture-absent: skipping");
      return;
    }
    check(fixtureMain != null, "w34b.rb-tree-map.fixture-present");
    check(harnessPath != null, "w34b.rb-tree-map.harness-present");

    String prevDebug = System.getProperty("jvmDirect.debug");
    System.setProperty("jvmDirect.debug", "true");
    java.io.ByteArrayOutputStream errBuf = new java.io.ByteArrayOutputStream();
    java.io.PrintStream prevErr = System.err;
    int status = -1;
    Path work = Files.createTempDirectory("w34b-rb-tree-map-");
    Path jar = work.resolve("rb-tree-map.jar");
    try {
      System.setErr(new java.io.PrintStream(errBuf, true, java.nio.charset.StandardCharsets.UTF_8));
      List<String> argv = new ArrayList<>(List.of("--opt-jstg=default", "--jar",
          jar.toString(), "--boot-docs", bootDocsDir.toString(), fixtureMain.toString()));
      argv.add(harnessPath.toString());
      status = Main.run(argv.toArray(new String[0]));
    } finally {
      System.setErr(prevErr);
      if (prevDebug == null) {
        System.clearProperty("jvmDirect.debug");
      } else {
        System.setProperty("jvmDirect.debug", prevDebug);
      }
    }
    check(status == 0, "w34b.rb-tree-map.real-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> app = new java.util.HashMap<>();
    try (JarFile jf = new JarFile(jar.toFile())) {
      java.util.Enumeration<JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        JarEntry je = en.nextElement();
        if (je.getName().endsWith(".class")) {
          app.put(je.getName(), jf.getInputStream(je).readAllBytes());
        }
      }
    } catch (Exception e) {
      fail("w34b.rb-tree-map.real-jar", String.valueOf(e));
      return;
    }
    byte[] mainClass = null;
    for (Map.Entry<String, byte[]> e : app.entrySet()) {
      String key = e.getKey();
      String className = key.substring(0, key.length() - ".class".length());
      try {
        Loader.check(className, className, e.getValue());
      } catch (Loader.Rejected ex) {
        fail("w34b.rb-tree-map.loader-check", className + ": " + ex.getMessage());
        return;
      }
      if (key.endsWith("hs/main/Main.class") || key.equals("hs/main/Main.class")
          || (key.endsWith("Main.class") && mainClass == null)) {
        mainClass = e.getValue();
      }
    }
    ok("w34b.rb-tree-map.loader-check");
    check(mainClass != null, "w34b.rb-tree-map.main-class-present");
    if (mainClass == null) {
      return;
    }
    boolean hasTopWorker = false;
    boolean hasLiftedWorker = false;
    for (MethodModel m : ClassFile.of().parse(mainClass).methods()) {
      String name = m.methodName().stringValue();
      if (name.matches("b\\d+\\$jvmDirect")) {
        hasTopWorker = true;
      }
      if (name.matches("jd\\d+\\$jvmDirect")) {
        hasLiftedWorker = true;
      }
    }
    check(hasTopWorker, "w34b.rb-tree-map.top-level-$jvmDirect-present");
    check(hasLiftedWorker, "w34b.rb-tree-map.lifted-$jvmDirect-present");

    // Admission evidence: $w$sfoldInorder1 pure with a lane, and its
    // $j helper (main2#lift15) likewise, both recorded admitted.
    String dbg = errBuf.toString(java.nio.charset.StandardCharsets.UTF_8);
    String foldKey = null;
    for (String line : dbg.split("\n")) {
      if (line.contains("$w$sfoldInorder1") && line.startsWith("W24DBG node=")) {
        foldKey = line;
        break;
      }
    }
    check(foldKey != null && foldKey.contains("pure=true")
        && foldKey.contains("inNodes=true"),
        "w34b.rb-tree-map.sfoldInorder1-pure-inNodes");
    check(dbg.contains("W24REC admitted=")
        && dbg.contains("$w$sfoldInorder1"),
        "w34b.rb-tree-map.sfoldInorder1-admitted");
    // Several `$j` join binders exist across the module; the spec names
    // the one owned by `main2`. Collect every main2 `$j` lift key and
    // require at least one to be pure, in-nodes, and admitted.
    List<String> jLifts = new ArrayList<>();
    for (String line : dbg.split("\n")) {
      if (line.startsWith("W24LIFT ") && line.contains("\"name\":\"$j\"")
          && line.contains("\"name\":\"main2\"")) {
        int h = line.indexOf("#lift");
        if (h >= 0) {
          int end = h + 5;
          while (end < line.length() && Character.isDigit(line.charAt(end))) {
            end++;
          }
          String key = line.substring(h, end);
          if (!jLifts.contains(key)) {
            jLifts.add(key);
          }
        }
      }
    }
    check(!jLifts.isEmpty(), "w34b.rb-tree-map.j-lift-key-found");
    boolean pureInNodes = false;
    boolean admitted = false;
    for (String line : dbg.split("\n")) {
      for (String jLift : jLifts) {
        if (line.startsWith("W24DBG node=") && line.contains(jLift)
            && line.contains("pure=true") && line.contains("inNodes=true")) {
          pureInNodes = true;
        }
        if (line.startsWith("W24REC admitted=") && line.contains(jLift)) {
          admitted = true;
        }
      }
    }
    check(pureInNodes, "w34b.rb-tree-map.j-pure-inNodes");
    check(admitted, "w34b.rb-tree-map.j-admitted");
  }
}


