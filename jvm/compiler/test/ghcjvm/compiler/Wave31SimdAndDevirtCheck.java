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
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.IncrementInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 31 verification: strip-mined {@code $pureRec} fuel, dual-mode
 * {@code SimdVectorOps} hidden kernels, and {@code $jvmDirect}
 * higher-order devirtualization with replay-soundness.
 *
 * <p>Pillar 1 ({@code $pureRec} activation-local {@code int} fuel with
 * 1024-iteration strip-mined inner tiles): a tail-sum loop over trip counts
 * {@code 0, 1, 2, 1023, 1024, 1025, 4095, 4096, 4097, 100_000} plus signed
 * {@code <=#} boundary runs at {@code Long.MIN_VALUE}/{@code Long.MAX_VALUE}
 * must match the Java oracle bit-for-bit; the emitted {@code $pureRec}
 * worker must carry the inner tile ({@code sipush 1024} bound plus an
 * {@code iinc} loop) with zero {@code putfield Fiber.fuel} inside the tile;
 * fuel accounting must be deterministic across fresh fibers and a
 * {@code checking}/{@code yieldToScheduler} fiber must stay exact.
 *
 * <p>Pillar 2 (dual-mode SIMD): {@code ByteArray} and {@code Addr} bulk
 * kernels (unsigned byte sum, mismatch/memchr scan, xor/and/or, popcount)
 * must match scalar oracles across lengths {@code 0..16389} and unaligned
 * offsets {@code 0..15}; a subprocess without {@code --add-modules} must
 * print {@code INACTIVE} with no incubator warning on stderr, and a
 * subprocess with {@code --add-modules=jdk.incubator.vector} must print
 * {@code ACTIVE}, both bit-identical.
 *
 * <p>Pillar 3 (higher-order {@code $jvmDirect}): word- and ref-returning
 * higher-order workers with the dynamic call in tail and in
 * {@code CaseE}-scrutinee position must compile, pass
 * {@link Loader#check}, run exactly on {@code $jvmDirect}-capable callees
 * and bounce exactly on an unevaluated {@code Thunk} or a
 * non-{@code $jvmDirect} callee; a body holding {@code HO_BARRIER_OPS}
 * must refuse scrutinee devirtualization (fail-closed); and the
 * {@code ghcjvm.jvmDirect.hoDevirt} kill-switch must disable admission
 * while keeping exact legacy runs.
 */
public final class Wave31SimdAndDevirtCheck {
  private Wave31SimdAndDevirtCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    if (args.length > 0 && args[0].equals("probe-vector")) {
      Probe.main(new String[0]);
      return;
    }
    try {
      pillar1PureRec();
      pillar1Regression();
      pillar1TileEligibility();
      pillar2Simd();
      pillar2Regression();
      pillar3HigherOrder();
      pillar3Regression();
      pillar3TwoCapture();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "Wave31SimdAndDevirtCheck: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  // ------------------------------------------------------------ JSTG harness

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

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", module, "d", name, null, -1);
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

  private static Doc docOf(String module, List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(true, binds)), ctors, Map.of(),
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

  private static void checkLoader(Compiled c, String what) {
    try {
      String internal = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      Loader.check(internal, internal, c.bytes());
      check(true, "w31: " + what + " passes Loader.check");
    } catch (Throwable t) {
      if (System.getProperty("w31.dumpThrowable") != null) {
        try {
          java.nio.file.Files.write(java.nio.file.Path.of("/tmp/w31m31p.class"), c.bytes());
          for (var e : ClassFile.of().parse(c.bytes()).constantPool()) {
            if (e.toString().contains("Throwable")) {
              System.out.println("THROWABLE-CP: " + e);
            }
          }
          for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
            if (m.code().isEmpty()) {
              continue;
            }
            var code = m.code().get();
            for (var a : code.attributes()) {
              String s = a.toString();
              if (s.contains("Throwable")) {
                System.out.println("THROWABLE-FRAME in " + m.methodName().stringValue()
                    + ": " + s);
              }
            }
          }
        } catch (Throwable t2) {
          t2.printStackTrace(System.out);
        }
      }
      check(false, "w31: " + what + " passes Loader.check: " + t);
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

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    return runEntryOn(new Fiber(fuel, stackLimit, false), c, module, entry, arity, argReps,
        resultReps, words, refs);
  }

  private static Fiber runEntryOn(Fiber f, Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs)
      throws Exception {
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

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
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

  private static List<MethodModel> jvmDirectMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$jvmDirect")) {
        out.add(m);
      }
    }
    return out;
  }

  private static boolean methodInvokes(MethodModel m, String owner, String name) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals(owner)
          && inv.method().name().stringValue().equals(name)) {
        return true;
      }
    }
    return false;
  }

  private static boolean methodReadsField(MethodModel m, String field) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")
          && fi.field().name().stringValue().equals(field)) {
        return true;
      }
    }
    return false;
  }

  // ------------------------------------------------------- Pillar 1: $pureRec

  private static final String M1 = "M31P";

  /** {@code sumTo idx lim acc}: tail-sum with a signed {@code <=#} bound. */
  private static Bind sumToBind() {
    Ident sumTo = gid(M1, "sumTo");
    Ident idx = lid("p1i");
    Ident lim = lid("p1l");
    Ident acc = lid("p1a");
    Ident c = lid("p1c");
    Ident i1 = lid("p1i1");
    Ident a1 = lid("p1a1");
    Expr rec = new App(sumTo, List.of(new VarArg(i1), new VarArg(lim), new VarArg(a1)));
    Expr accStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(idx)), INT, null),
        localBinder(a1, INT), primInt(), List.of(new Alt("default", null, null, List.of(), rec)));
    Expr idxStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(idx), new LitArg(intLit("1"))), INT, null),
        localBinder(i1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), accStep)));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(idx), new VarArg(lim)), INT, null),
        localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), idxStep),
            new Alt("default", null, null, List.of(), new App(acc, List.of()))));
    return fun(sumTo, List.of(localBinder(idx, INT), localBinder(lim, INT),
        localBinder(acc, INT)), INT, body);
  }

  /** Driver {@code goSum lo hi = case sumTo lo hi 0 of r -> r} (outside the SCC). */
  private static Bind goSumBind() {
    Ident go = gid(M1, "goSum");
    Ident sumTo = gid(M1, "sumTo");
    Ident lo = lid("p1go0");
    Ident hi = lid("p1go1");
    Ident r = lid("p1gor");
    Expr body = new CaseE(
        new App(sumTo,
            List.of(new VarArg(lo), new VarArg(hi), new LitArg(intLit("0")))),
        localBinder(r, INT), primInt(), List.of(new Alt("default", null, null, List.of(),
            new App(r, List.of()))));
    return fun(go, List.of(localBinder(lo, INT), localBinder(hi, INT)), INT, body);
  }

  private static long sumOracle(long lo, long hi) {
    long s = 0;
    long i = lo;
    while (true) {
      s += i;
      if (i == hi) {
        break;
      }
      i++;
    }
    return s;
  }

  private static void pillar1PureRec() throws Exception {
    Doc doc = docOf(M1, List.of(sumToBind(), goSumBind()), Map.of());
    // Admission: sumTo must take the $pureRec worker; the driver stays eager.
    Map<String, Closure> topFns = new LinkedHashMap<>();
    Map<String, Closure> allRhs = new LinkedHashMap<>();
    for (Bind b : List.of(sumToBind(), goSumBind())) {
      if (b.rhs() instanceof Closure cl) {
        topFns.put(b.binder().id().key(), cl);
        allRhs.put(b.binder().id().key(), cl);
      }
    }
    Map<String, PureWorkerLowering.Verdict> pure =
        PureWorkerLowering.analyze(topFns, allRhs, k -> null, k -> false);
    check(pure.getOrDefault(gid(M1, "sumTo").key(),
        PureWorkerLowering.Verdict.NONE).pureRec(), "w31: sumTo admitted to $pureRec");
    check(!pure.getOrDefault(gid(M1, "goSum").key(),
        PureWorkerLowering.Verdict.NONE).pureRec(), "w31: goSum stays eager");

    Compiled c = compileDoc(doc);
    checkLoader(c, "w31 $pureRec tail-sum module");
    List<MethodModel> workers = pureRecMethods(c.bytes());
    check(workers.size() == 1, "w31: exactly one $pureRec worker (n=" + workers.size() + ")");
    if (workers.isEmpty()) {
      return;
    }
    MethodModel w = workers.get(0);

    // Structural tile proof: the worker carries the 1024 bound plus an iinc
    // loop, and the innermost iinc loop holds zero `putfield Fiber.fuel`.
    boolean has1024 = false;
    for (CodeElement el : codeOf(w)) {
      if (el instanceof ConstantInstruction ci && ci.constantValue() instanceof Integer i
          && i == 1024) {
        has1024 = true;
      }
    }
    check(has1024, "w31: $pureRec worker carries the 1024 tile bound");
    List<CodeElement> els = codeOf(w);
    Map<Label, Integer> labelPos = new IdentityHashMap<>();
    for (int i = 0; i < els.size(); i++) {
      if (els.get(i) instanceof Label l) {
        labelPos.putIfAbsent(l, i);
      }
    }
    int bestLo = -1;
    int bestHi = -1;
    for (int i = 0; i < els.size(); i++) {
      if (els.get(i) instanceof BranchInstruction br) {
        Integer p = labelPos.get(br.target());
        if (p == null || p >= i) {
          continue;
        }
        boolean hasIinc = false;
        for (int k = p; k <= i; k++) {
          if (els.get(k) instanceof IncrementInstruction) {
            hasIinc = true;
            break;
          }
        }
        if (hasIinc && (bestLo < 0 || (i - p) < (bestHi - bestLo))) {
          bestLo = p;
          bestHi = i;
        }
      }
    }
    check(bestLo >= 0, "w31: $pureRec worker has an iinc inner-tile loop");
    if (bestLo >= 0) {
      int puts = 0;
      for (int k = bestLo; k <= bestHi; k++) {
        if (els.get(k) instanceof FieldInstruction fi
            && fi.opcode() == Opcode.PUTFIELD
            && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && fi.field().name().stringValue().equals("fuel")) {
          puts++;
        }
      }
      check(puts == 0,
          "w31: inner tile holds zero putfield Fiber.fuel (puts=" + puts + ")");
    }
    // The quantum boundary still polls every abort gate.
    boolean pollsAll = true;
    for (String gate : List.of("checking", "deliveringAsync", "allocLimitEnabled",
        "yieldToScheduler")) {
      pollsAll &= methodReadsField(w, gate);
    }
    check(pollsAll, "w31: $pureRec worker polls all four abort gates at the quantum");

    // Exact parity across tile boundaries, multi-quantum refill, and bailout.
    long[][] trips = {{5, 4}, {7, 7}, {0, 1}, {-5, 5}, {0, 1022}, {0, 1023}, {0, 1024},
        {0, 4094}, {0, 4095}, {0, 4096}, {1, 100000}};
    for (long[] t : trips) {
      long want = t[0] > t[1] ? 0 : sumOracle(t[0], t[1]);
      Fiber f = runEntry(c, M1, "goSum", 2, List.of("int", "int"), List.of("int"),
          new long[] {t[0], t[1]}, new Object[0], 1 << 20, 1 << 20);
      check(f.w[0] == want,
          "w31: tail-sum [" + t[0] + "," + t[1] + "] exact (got=" + f.w[0] + " want=" + want
              + ")");
    }
    // Signed wraparound boundaries: the crossing must not wrap the bound.
    long loMin = Long.MIN_VALUE;
    long hiMin = Long.MIN_VALUE + 499;
    Fiber fmin = runEntry(c, M1, "goSum", 2, List.of("int", "int"), List.of("int"),
        new long[] {loMin, hiMin}, new Object[0], 1 << 20, 1 << 20);
    check(fmin.w[0] == sumOracle(loMin, hiMin),
        "w31: tail-sum Long.MIN_VALUE boundary exact (got=" + fmin.w[0] + ")");
    // Note: in `while (idx <=# lim) idx = idx +# 1#`, `lim = Long.MAX_VALUE`
    // is a non-terminating STG loop because `x <=# Long.MAX_VALUE` holds for
    // every 64-bit signed value; `Long.MAX_VALUE - 1` is the maximal
    // terminating `<=#` bound and directly exercises `(idx + 1024)` signed
    // overflow in tile-entry guards (`(Long.MAX_VALUE - 500) + 1024 < 0`).
    long loMax = Long.MAX_VALUE - 500;
    long hiMax = Long.MAX_VALUE - 1;
    Fiber fmax = runEntry(c, M1, "goSum", 2, List.of("int", "int"), List.of("int"),
        new long[] {loMax, hiMax}, new Object[0], 1 << 20, 1 << 20);
    check(fmax.w[0] == sumOracle(loMax, hiMax),
        "w31: tail-sum Long.MAX_VALUE boundary exact, no <=# wrap (got=" + fmax.w[0] + ")");

    // Fuel conservation: two fresh fibers consume bit-identical fuel.
    Fiber fa = runEntry(c, M1, "goSum", 2, List.of("int", "int"), List.of("int"),
        new long[] {1, 100000}, new Object[0], 1 << 20, 1 << 20);
    Fiber fb = runEntry(c, M1, "goSum", 2, List.of("int", "int"), List.of("int"),
        new long[] {1, 100000}, new Object[0], 1 << 20, 1 << 20);
    check(fa.w[0] == fb.w[0] && fa.fuel == fb.fuel,
        "w31: fuel accounting deterministic (fuel=" + fa.fuel + "/" + fb.fuel + ")");

    // Async responsiveness: a checking fiber stays exact, as does a yielding one.
    Fiber chk = runEntryOn(new Fiber(1 << 20, 1 << 20, true), c, M1, "goSum", 2,
        List.of("int", "int"), List.of("int"), new long[] {1, 100000}, new Object[0]);
    check(chk.w[0] == sumOracle(1, 100000),
        "w31: checking fiber stays exact (got=" + chk.w[0] + ")");
    Fiber yf = new Fiber(1 << 20, 1 << 20, false);
    yf.yieldToScheduler = true;
    runEntryOn(yf, c, M1, "goSum", 2, List.of("int", "int"), List.of("int"),
        new long[] {1, 1000}, new Object[0]);
    check(yf.w[0] == sumOracle(1, 1000),
        "w31: yieldToScheduler fiber stays exact (got=" + yf.w[0] + ")");
  }

  // --------------------------------------------- Pillar 1 regression probes

  /**
   * {@code go n acc}: {@code ==#}-counted tail loop with case-bound temps
   * (the canonical strip-mine shape): {@code case ==# n 0 of 1# -> acc;
   * _ -> let n1 = -# n 1; a1 = +# acc n in go n1 a1}.
   */
  private static Bind eqCountBind(String module, String name) {
    Ident self = gid(module, name);
    Ident n = lid("p1eqn");
    Ident acc = lid("p1eqa");
    Ident c = lid("p1eqc");
    Ident n1 = lid("p1eqn1");
    Ident a1 = lid("p1eqa1");
    Expr rec = new App(self, List.of(new VarArg(n1), new VarArg(a1)));
    Expr accStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(n)), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr idxStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), accStep)));
    Expr body = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), idxStep)));
    return fun(self, List.of(localBinder(n, INT), localBinder(acc, INT)), INT, body);
  }

  private static Bind eqCountDriver(String module, String goName, String target) {
    Ident go = gid(module, goName);
    Ident tgt = gid(module, target);
    Ident n = lid("p1eqdn");
    Ident r = lid("p1eqdr");
    Expr body = new CaseE(new App(tgt,
        List.of(new VarArg(n), new LitArg(intLit("0")))),
        localBinder(r, INT), primInt(), List.of(new Alt("default", null, null, List.of(),
            new App(r, List.of()))));
    return fun(go, List.of(localBinder(n, INT)), INT, body);
  }

  private static void pillar1Regression() throws Exception {
    String m = "M31Q";
    // --- P1-1: ==# counted loop (n = 10_000_000): zero fallback, exact fuel.
    {
      String w = "eqCount";
      String go = "goEq";
      Doc doc = docOf(m, List.of(eqCountBind(m, w), eqCountDriver(m, go, w)), Map.of());
      PureWorkerLowering.resetTiledLoopCount();
      Compiled cc1 = compileDoc(doc);
      checkLoader(cc1, "w31 P1-1 ==# counted module");
      check(PureWorkerLowering.tiledLoopCount() >= 1,
          "w31 P1-1: counted loop strip-mined (tiles=" + PureWorkerLowering.tiledLoopCount()
              + ")");
      long n = 10_000_000L;
      long want = n * (n + 1) / 2;
      // Baseline: zero-trip run pushes only the entry frames (no backedge,
      // no tile body, no fallback): every longer exact run must match it.
      long baseFuel = 1 << 20;
      Fiber base = runEntry(cc1, m, go, 1, List.of("int"), List.of("int"),
          new long[] {0}, new Object[0], baseFuel, 1 << 20);
      check(base.w[0] == 0, "w31 P1-1: zero-trip exact (got=" + base.w[0] + ")");
      check(baseFuel - base.fuel == 1,
          "w31 P1-1: zero-trip costs the single entry tick (delta=" + (baseFuel - base.fuel)
              + ")");
      long fuel0 = 32_000_000L;
      Fiber f = runEntry(cc1, m, go, 1, List.of("int"), List.of("int"),
          new long[] {n}, new Object[0], fuel0, 1 << 20);
      check(f.w[0] == want, "w31 P1-1: n=10M exact (got=" + f.w[0] + " want=" + want + ")");
      check(fuel0 - f.fuel == n + 1,
          "w31 P1-1: exact Fiber.fuel delta (delta=" + (fuel0 - f.fuel) + " want=" + (n + 1)
              + ")");
      check(f.framesPushed == base.framesPushed,
          "w31 P1-1: zero fallback (frames " + f.framesPushed + " == " + base.framesPushed
              + ")");
      Fiber f2 = runEntry(cc1, m, go, 1, List.of("int"), List.of("int"),
          new long[] {n}, new Object[0], fuel0, 1 << 20);
      check(f2.w[0] == f.w[0] && f2.fuel == f.fuel
          && f2.framesPushed == f.framesPushed,
          "w31 P1-1: run-to-run deterministic");
    }
    // --- P1-2: tile + scalar tail exact fuel (n = 2500, partial final tile).
    {
      String w = "eqPart";
      String go = "goPart";
      Doc doc = docOf(m, List.of(eqCountBind(m, w), eqCountDriver(m, go, w)), Map.of());
      PureWorkerLowering.resetTiledLoopCount();
      Compiled cc2 = compileDoc(doc);
      checkLoader(cc2, "w31 P1-2 partial-tile module");
      check(PureWorkerLowering.tiledLoopCount() >= 1,
          "w31 P1-2: partial-trip loop strip-mined (tiles="
              + PureWorkerLowering.tiledLoopCount() + ")");
      long n = 2500L;
      long want = n * (n + 1) / 2;
      long baseFuel2 = 1 << 20;
      Fiber base = runEntry(cc2, m, go, 1, List.of("int"), List.of("int"),
          new long[] {0}, new Object[0], baseFuel2, 1 << 20);
      check(baseFuel2 - base.fuel == 1, "w31 P1-2: zero-trip costs one tick");
      long fuel0 = 1 << 20;
      Fiber f = runEntry(cc2, m, go, 1, List.of("int"), List.of("int"),
          new long[] {n}, new Object[0], fuel0, 1 << 20);
      check(f.w[0] == want, "w31 P1-2: n=2500 exact (got=" + f.w[0] + ")");
      check(fuel0 - f.fuel == n + 1,
          "w31 P1-2: tile-boundary fuel exact (delta=" + (fuel0 - f.fuel) + " want=" + (n + 1)
              + ")");
      check(f.framesPushed == base.framesPushed,
          "w31 P1-2: zero fallback across the tile/tail boundary");
    }
    // --- P1-3: in-tile guard abort (quotInt# hits 0/0 mid-tile at iter 5000).
    {
      String w = "eqDiv";
      String go = "goDiv";
      Ident self = gid(m, w);
      Ident n = lid("p1dvn");
      Ident acc = lid("p1dva");
      Ident c = lid("p1dvc");
      Ident n1 = lid("p1dvn1");
      Ident a1 = lid("p1dva1");
      Ident d = lid("p1dvd");
      Ident q = lid("p1dvq");
      Expr rec = new App(self, List.of(new VarArg(n1), new VarArg(a1)));
      Expr accStep = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(q)), INT, null),
          localBinder(a1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), rec)));
      // The divisor gets a case-bound temp of its own for the tile walk.
      Expr divFirst = new CaseE(
          new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("5000"))), INT,
              null),
          localBinder(d, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(),
              new CaseE(
                  new OpE(primop("quotInt#"),
                      List.of(new LitArg(intLit("1000")), new VarArg(d)), INT, null),
                  localBinder(q, INT), primInt(),
                  List.of(new Alt("default", null, null, List.of(), accStepAfter(n1, n,
                      a1, acc, rec)))))));
      Expr body2 = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
          localBinder(c, INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
              new Alt("default", null, null, List.of(),
                  new CaseE(
                      new OpE(primop("-#"),
                          List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
                      localBinder(n1, INT), primInt(),
                      List.of(new Alt("default", null, null, List.of(), divFirst))))));
      Bind wb = fun(self, List.of(localBinder(n, INT), localBinder(acc, INT)), INT, body2);
      Bind gb = eqCountDriver(m, go, w);
      Doc doc = docOf(m, List.of(wb, gb), Map.of());
      PureWorkerLowering.resetTiledLoopCount();
      Compiled cc3 = compileDoc(doc);
      checkLoader(cc3, "w31 P1-3 guard-abort module");
      check(PureWorkerLowering.tiledLoopCount() >= 1,
          "w31 P1-3: guarded loop strip-mined (tiles=" + PureWorkerLowering.tiledLoopCount()
              + ")");
      // The divisor hits zero at n = 5000 (iteration 5000 of 10000): the
      // in-tile guard aborts, the tile trampoline refunds SIMD_TILE -
      // tileCount, and the eager fallback raises identically.
      Fiber base = runEntry(cc3, m, go, 1, List.of("int"), List.of("int"),
          new long[] {0}, new Object[0], 1 << 20, 1 << 20);
      check(base.w[0] == 0, "w31 P1-3: zero-trip exact (got=" + base.w[0] + ")");
      Throwable workerEx = runCatching(cc3, m, go, new long[] {10000}, 1 << 20);
      check(workerEx != null,
          "w31 P1-3: in-tile guard aborts (raised="
              + (workerEx == null ? "none" : workerEx.getClass().getSimpleName()) + ")");
      System.setProperty("ghcjvm.noPureWorker", "true");
      Throwable eagerEx;
      try {
        Compiled legacy = compileDoc(doc);
        eagerEx = runCatching(legacy, m, go, new long[] {10000}, 1 << 20);
      } finally {
        System.clearProperty("ghcjvm.noPureWorker");
      }
      if (workerEx != null && eagerEx != null) {
        check(workerEx.getClass().equals(eagerEx.getClass()),
            "w31 P1-3: abort-then-raise parity ("
                + workerEx.getClass().getSimpleName() + " == "
                + eagerEx.getClass().getSimpleName() + ")");
      } else {
        check(false, "w31 P1-3: both modes raise (worker="
            + (workerEx == null ? "none" : workerEx.getClass().getSimpleName())
            + " eager=" + (eagerEx == null ? "none" : eagerEx.getClass().getSimpleName())
            + ")");
      }
      if (workerEx != null) {
        // Re-run on a fresh fiber: the abort path is deterministic.
        Throwable again = runCatching(cc3, m, go, new long[] {10000}, 1 << 20);
        check(again != null && again.getClass().equals(workerEx.getClass()),
            "w31 P1-3: guard abort deterministic");
      }
    }
    // --- P1-4: dual self-call with mismatched steps refuses tiling.
    // Even steps down by 2, odd steps down by 1: always terminates, but the
    // two backedges disagree, so no single tile plan exists (fail-closed).
    {
      String w = "eqTwo";
      String go = "goTwo";
      Ident self = gid(m, w);
      Ident n = lid("p1twn");
      Ident acc = lid("p1twa");
      Ident c = lid("p1twc");
      Ident p = lid("p1twp");
      Ident n1 = lid("p1twn1");
      Ident a1 = lid("p1twa1");
      Ident n2 = lid("p1twn2");
      Ident a2 = lid("p1twa2");
      Expr rec1 = new App(self, List.of(new VarArg(n1), new VarArg(a1)));
      Expr accStep1 = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(n)), INT, null),
          localBinder(a1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), rec1)));
      Expr idxStep1 = new CaseE(
          new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
          localBinder(n1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), accStep1)));
      Expr rec2 = new App(self, List.of(new VarArg(n2), new VarArg(a2)));
      Expr accStep2 = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(n)), INT, null),
          localBinder(a2, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), rec2)));
      Expr idxStep2 = new CaseE(
          new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("2"))), INT, null),
          localBinder(n2, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), accStep2)));
      Expr parity = new CaseE(
          new OpE(primop("remInt#"),
              List.of(new VarArg(n), new LitArg(intLit("2"))), INT, null),
          localBinder(p, INT), primInt(),
          List.of(new Alt("lit", null, intLit("0"), List.of(), idxStep2),
              new Alt("default", null, null, List.of(), idxStep1)));
      Expr body = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
          localBinder(c, INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
              new Alt("default", null, null, List.of(), parity)));
      Bind wb = fun(self, List.of(localBinder(n, INT), localBinder(acc, INT)), INT, body);
      Bind gb = eqCountDriver(m, go, w);
      Doc doc = docOf(m, List.of(wb, gb), Map.of());
      PureWorkerLowering.resetTiledLoopCount();
      Compiled cc4 = compileDoc(doc);
      checkLoader(cc4, "w31 P1-4 dual-step module");
      check(PureWorkerLowering.tiledLoopCount() == 0,
          "w31 P1-4: mismatched steps refuse tiling (tiles="
              + PureWorkerLowering.tiledLoopCount() + ")");
      long twoWant = 0;
      for (long i = 1000; i != 0; i -= (i % 2 == 0) ? 2 : 1) {
        twoWant += i;
      }
      Fiber f = runEntry(cc4, m, go, 1, List.of("int"), List.of("int"),
          new long[] {1000}, new Object[0], 1 << 20, 1 << 20);
      check(f.w[0] == twoWant, "w31 P1-4: dual-step exact (got=" + f.w[0] + " want="
          + twoWant + ")");
    }
    // --- P1-5: value-position self call refuses activation-local fuel.
    {
      String w = "eqNest";
      String go = "goNest";
      Ident self = gid(m, w);
      Ident n = lid("p1nsn");
      Ident c = lid("p1nsc");
      Ident n1 = lid("p1nsn1");
      Ident r = lid("p1nsr");
      Ident r2 = lid("p1nsr2");
      Expr tail = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(n)), INT, null),
          localBinder(r2, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), new App(r2, List.of()))));
      Expr nest = new CaseE(
          new App(self, List.of(new VarArg(n1))), localBinder(r, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), tail)));
      Expr idxStep = new CaseE(
          new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
          localBinder(n1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), nest)));
      Expr body = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
          localBinder(c, INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
              new Alt("default", null, null, List.of(), idxStep)));
      Bind wb = fun(self, List.of(localBinder(n, INT)), INT, body);
      check(PureWorkerLowering.hasValueSelfCall(wb.rhs() instanceof Closure cl ? cl.body()
          : body, self.key(), true), "w31 P1-5: value-position self call detected");
      Ident goId = gid(m, go);
      Ident dn = lid("p1nsdn");
      Ident rr = lid("p1nsdr");
      Bind gb = fun(goId, List.of(localBinder(dn, INT)), INT,
          new CaseE(new App(self, List.of(new VarArg(dn))), localBinder(rr, INT), primInt(),
              List.of(new Alt("default", null, null, List.of(),
                  new App(rr, List.of())))));
      Doc doc = docOf(m, List.of(wb, gb), Map.of());
      PureWorkerLowering.resetTiledLoopCount();
      Compiled cc5 = compileDoc(doc);
      checkLoader(cc5, "w31 P1-5 value-recursion module");
      check(PureWorkerLowering.tiledLoopCount() == 0,
          "w31 P1-5: non-tail self recursion refuses tiling (tiles="
              + PureWorkerLowering.tiledLoopCount() + ")");
      Fiber f = runEntry(cc5, m, go, 1, List.of("int"), List.of("int"),
          new long[] {1000}, new Object[0], 1 << 20, 1 << 20);
      check(f.w[0] == 500500L, "w31 P1-5: nested recursion exact (got=" + f.w[0] + ")");
    }
  }

  // --------------------------------- W28F: tile-eligibility gates

  /**
   * W28F: {@code goFus}: {@code fusionKernel}-shaped counted loop with 6
   * arithmetic primops per step ({@code (i+a)*33+b} accumulation over a
   * 5-word state). {@code TilePlan} must refuse (no 1024-copy duplication
   * past HotSpot C2's inlining sweet spot), while the 3-primop tail-sum
   * loop stays tiled.
   */
  private static Bind fusionShapedBind(String module, String name) {
    Ident self = gid(module, name);
    Ident acc = lid("q1acc");
    Ident idx = lid("q1i");
    Ident a = lid("q1a");
    Ident b = lid("q1b");
    Ident lim = lid("q1lim");
    Ident t1 = lid("q1t1");
    Ident t2 = lid("q1t2");
    Ident t3 = lid("q1t3");
    Ident a1 = lid("q1a1");
    Ident i1 = lid("q1i1");
    Ident c = lid("q1c");
    Expr rec = new App(self, List.of(new VarArg(a1), new VarArg(i1), new VarArg(a),
        new VarArg(b), new VarArg(lim)));
    Expr idxStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(idx), new LitArg(intLit("1"))), INT, null),
        localBinder(i1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr accStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(t3)), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), idxStep)));
    Expr mulStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(t2), new VarArg(b)), INT, null),
        localBinder(t3, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), accStep)));
    Expr sclStep = new CaseE(
        new OpE(primop("*#"), List.of(new VarArg(t1), new LitArg(intLit("33"))), INT, null),
        localBinder(t2, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), mulStep)));
    Expr addStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(idx), new VarArg(a)), INT, null),
        localBinder(t1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), sclStep)));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(idx), new VarArg(lim)), INT, null),
        localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), addStep),
            new Alt("default", null, null, List.of(), new App(acc, List.of()))));
    return fun(self,
        List.of(localBinder(acc, INT), localBinder(idx, INT), localBinder(a, INT),
            localBinder(b, INT), localBinder(lim, INT)),
        INT, body);
  }

  /** Driver {@code goF lo hi = case goFus 0 lo 5 7 hi of r -> r}. */
  private static Bind fusionDriverBind(String module, String goName, String target) {
    Ident go = gid(module, goName);
    Ident tgt = gid(module, target);
    Ident lo = lid("q1dlo");
    Ident hi = lid("q1dhi");
    Ident r = lid("q1dr");
    Expr body = new CaseE(new App(tgt,
        List.of(new LitArg(intLit("0")), new VarArg(lo), new LitArg(intLit("5")),
            new LitArg(intLit("7")), new VarArg(hi))),
        localBinder(r, INT), primInt(), List.of(new Alt("default", null, null, List.of(),
            new App(r, List.of()))));
    return fun(go, List.of(localBinder(lo, INT), localBinder(hi, INT)), INT, body);
  }

  private static long fusionOracle(long lo, long hi) {
    long acc = 0;
    for (long i = lo; i <= hi; i++) {
      acc += (i + 5) * 33 + 7;
    }
    return acc;
  }

  private static void pillar1TileEligibility() throws Exception {
    // Control: the 3-primop tail-sum loop stays tiled.
    PureWorkerLowering.resetTiledLoopCount();
    Compiled cSum = compileDoc(docOf(M1, List.of(sumToBind(), goSumBind()), Map.of()));
    check(PureWorkerLowering.tiledLoopCount() == 1,
        "w28f: tail-sum stays tiled (tiles=" + PureWorkerLowering.tiledLoopCount() + ")");
    // Fusion-shaped multi-op loop: admitted to $pureRec but NOT tiled.
    String m = "M31T";
    PureWorkerLowering.resetTiledLoopCount();
    Compiled cFus =
        compileDoc(docOf(m, List.of(fusionShapedBind(m, "goFus"), fusionDriverBind(m, "goF", "goFus")),
            Map.of()));
    checkLoader(cFus, "w28f fusion-shaped module");
    check(PureWorkerLowering.tiledLoopCount() == 0,
        "w28f: fusionKernel-shaped multi-op loop refuses TilePlan (tiles="
            + PureWorkerLowering.tiledLoopCount() + ")");
    for (long[] t : new long[][] {{1, 50}, {0, 0}, {5, 5}}) {
      Fiber f = runEntry(cFus, m, "goF", 2, List.of("int", "int"), List.of("int"),
          new long[] {t[0], t[1]}, new Object[0], 1 << 20, 1 << 20);
      check(f.w[0] == fusionOracle(t[0], t[1]),
          "w28f: untiled fusion-shaped loop exact [" + t[0] + "," + t[1] + "] (got=" + f.w[0]
              + " want=" + fusionOracle(t[0], t[1]) + ")");
    }
    // The control module still runs exactly (no collateral from the gates).
    Fiber g = runEntry(cSum, M1, "goSum", 2, List.of("int", "int"), List.of("int"),
        new long[] {1, 1000}, new Object[0], 1 << 20, 1 << 20);
    check(g.w[0] == sumOracle(1, 1000), "w28f: tiled tail-sum stays exact (got=" + g.w[0] + ")");
  }

  private static Expr accStepAfter(Ident n1, Ident n, Ident a1, Ident acc, Expr rec) {
    return new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(n)), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
  }

  private static Throwable runCatching(Compiled c, String module, String entry,
      long[] words, long fuel) {
    try {
      runEntry(c, module, entry, 1, List.of("int"), List.of("int"), words, new Object[0],
          fuel, 1 << 20);
      return null;
    } catch (Throwable t) {
      return t;
    }
  }

  // ------------------------------------------------------------- Pillar 2: SIMD

  private static long splitmix64(long[] st) {
    long z = (st[0] += 0x9E3779B97F4A7C15L);
    z = (z ^ (z >>> 30)) * 0xBF58476D1CE4E5B9L;
    z = (z ^ (z >>> 27)) * 0x94D049BB133111EBL;
    return z ^ (z >>> 31);
  }

  private static long[] randWords(int n, long seed) {
    long[] st = {seed};
    long[] w = new long[n];
    for (int i = 0; i < n; i++) {
      w[i] = splitmix64(st);
    }
    return w;
  }

  private static long byteRef(long[] w, long bi) {
    return (w[(int) (bi >>> 3)] >>> ((bi & 7) * 8)) & 0xFFL;
  }

  private static long sumRef(long[] w, int off, int len) {
    long s = 0;
    for (long i = 0; i < len; i++) {
      s += byteRef(w, (long) off + i);
    }
    return s;
  }

  private static int scanRef(long[] w, int off, int len, byte needle) {
    for (int i = 0; i < len; i++) {
      if ((byte) byteRef(w, (long) off + i) == needle) {
        return off + i;
      }
    }
    return -1;
  }

  private static long popRef(long[] w, int wordOff, int wordCount) {
    long s = 0;
    for (int i = 0; i < wordCount; i++) {
      s += Long.bitCount(w[wordOff + i]);
    }
    return s;
  }

  private static int sign(long v) {
    return Long.compare(v, 0);
  }

  private static void pillar2Simd() throws Exception {
    int[] lens = {0, 1, 7, 8, 15, 16, 31, 32, 63, 64, 127, 128, 4097, 16389};
    // Raw word-lane kernels across every length and unaligned offset.
    for (int len : lens) {
      for (int off = 0; off <= 15; off++) {
        int words = ((off + len) + 7) / 8 + 1;
        long[] w = randWords(words, 0x51ED31L + len * 131L + off);
        check(ghcjvm.rts.ByteArray.sumUnsignedBytes(w, off, len) == sumRef(w, off, len),
            "w31: sum len=" + len + " off=" + off);
        byte needle = (byte) (w.length > 1 ? (w[1] >>> 40) : 0xA5);
        check(ghcjvm.rts.ByteArray.scanByte(w, off, len, needle) == scanRef(w, off, len, needle),
            "w31: scan len=" + len + " off=" + off);
      }
    }
    // Absent-needle scans stay -1 on both sides of the vector threshold.
    for (int len : new int[] {63, 64, 65, 4097}) {
      long[] w = new long[(len + 7) / 8 + 1];
      java.util.Arrays.fill(w, 0x0101010101010101L);
      check(ghcjvm.rts.ByteArray.scanByte(w, 0, len, (byte) 0x7F) == -1,
          "w31: absent scan len=" + len);
    }
    // Word-lane logic/popcount kernels.
    for (int wc : new int[] {0, 1, 3, 8, 9, 33, 257}) {
      long[] a = randWords(wc + 2, 0xA0A0L + wc);
      long[] b = randWords(wc + 2, 0xB0B0L + wc);
      long[] d = new long[wc + 2];
      long[] e = new long[wc + 2];
      long[] f = new long[wc + 2];
      ghcjvm.rts.ByteArray.xorWords(d, 1, a, 1, b, 1, wc);
      ghcjvm.rts.ByteArray.andWords(e, 1, a, 1, b, 1, wc);
      ghcjvm.rts.ByteArray.orWords(f, 1, a, 1, b, 1, wc);
      boolean lanok = true;
      for (int i = 0; i < wc; i++) {
        lanok &= d[1 + i] == (a[1 + i] ^ b[1 + i]);
        lanok &= e[1 + i] == (a[1 + i] & b[1 + i]);
        lanok &= f[1 + i] == (a[1 + i] | b[1 + i]);
      }
      check(lanok, "w31: xor/and/or words=" + wc);
      check(ghcjvm.rts.ByteArray.popCountWords(a, 1, wc) == popRef(a, 1, wc),
          "w31: popcount words=" + wc);
    }
    // Mismatch-finder through xor + first-nonzero scan (compare semantics):
    // equal spans xor to all-zero (no 0xFF byte anywhere), and flipping one
    // full byte makes exactly that position 0xFF, so scanning for 0xFF
    // locates the first divergence.
    for (int len : new int[] {0, 1, 7, 8, 16, 64, 4097}) {
      long[] a = randWords((len + 7) / 8 + 1, 0xC0L + len);
      long[] b = a.clone();
      long[] x = new long[a.length];
      ghcjvm.rts.ByteArray.xorWords(x, 0, a, 0, b, 0, a.length);
      check(ghcjvm.rts.ByteArray.scanByte(x, 0, len, (byte) 0xFF) == -1,
          "w31: equal-span mismatch len=" + len);
      if (len > 0) {
        int at = len / 2;
        b[at >>> 3] ^= 0xFFL << ((at & 7) * 8);
        ghcjvm.rts.ByteArray.xorWords(x, 0, a, 0, b, 0, a.length);
        int hit = ghcjvm.rts.ByteArray.scanByte(x, 0, len, (byte) 0xFF);
        int firstDiff = -1;
        for (int i = 0; i < len; i++) {
          if (byteRef(a, i) != byteRef(b, i)) {
            firstDiff = i;
            break;
          }
        }
        int want = firstDiff < 0 ? -1 : sign(byteRef(a, firstDiff) - byteRef(b, firstDiff));
        int got = hit < 0 ? -1
            : sign(byteRef(a, hit) - byteRef(b, hit));
        check(hit == firstDiff && got == want,
            "w31: mismatch len=" + len + " at=" + hit + " sign=" + got);
      }
    }
    // Addr kernels over native segments (unaligned bases included).
    int[] alens = {0, 1, 7, 8, 15, 16, 31, 32, 63, 64, 127, 128, 4097};
    for (int len : alens) {
      for (int off : new int[] {0, 1, 7, 8, 15}) {
        try (NativeSegment seg = new NativeSegment((long) off + len + 16)) {
          long[] w = randWords((len + 7) / 8 + 2, 0x5EEDL + len);
          for (int i = 0; i < off + len; i++) {
            seg.setByte(i, (byte) byteRef(w, i));
          }
          long want = 0;
          for (int i = 0; i < len; i++) {
            want += byteRef(w, (long) off + i);
          }
          check(Addr.sumBytes(seg, off, len) == want,
              "w31: addr sum len=" + len + " off=" + off);
          byte needle = (byte) byteRef(w, off + (len > 3 ? 3 : 0));
          int wantIdx = -1;
          for (int i = 0; i < len; i++) {
            if ((byte) byteRef(w, (long) off + i) == needle) {
              wantIdx = i;
              break;
            }
          }
          check(Addr.indexOfByte(seg, off, len, needle) == wantIdx,
              "w31: addr scan len=" + len + " off=" + off);
        }
      }
    }
    // Addr popcount/xor over native words, plus the boxed-carrier path.
    try (NativeSegment seg = new NativeSegment(8 * 300)) {
      long[] w = randWords(300, 0xB17L);
      for (int i = 0; i < 300; i++) {
        seg.setLong(i * 8L, w[i]);
      }
      check(Addr.popCountWords(seg, 0, 257) == popRef(w, 0, 257), "w31: addr popcount");
      try (NativeSegment dst = new NativeSegment(8 * 300);
          NativeSegment src = new NativeSegment(8 * 300)) {
        for (int i = 0; i < 300; i++) {
          dst.setLong(i * 8L, w[i]);
          src.setLong(i * 8L, ~w[i]);
        }
        Addr.xorWords(dst, 16, src, 16, 100);
        boolean xok = true;
        for (int i = 0; i < 100; i++) {
          xok &= dst.getLong(16 + i * 8L) == (w[2 + i] ^ ~w[2 + i]);
        }
        check(xok, "w31: addr xor");
      }
      Addr carrier = Addr.box(seg, 24);
      // Carrier-relative span: bytes [24, 88) are words w[3..10]; the shift
      // must advance across words (a bare w[3] >>> (i * 8) wraps at 64 bits
      // and re-sums w[3] eight times).
      long want = 0;
      for (int i = 0; i < 64; i++) {
        want += (w[3 + (i >>> 3)] >>> ((i & 7) * 8)) & 0xFFL;
      }
      check(Addr.sumBytes(carrier, 0, 64) == want, "w31: addr boxed-carrier sum");
    }
    // STATIC-bytes Addr path (no native segment needed).
    {
      long[] w = randWords(600, 0x5A17L);
      byte[] payload = new byte[4096];
      for (int i = 0; i < payload.length; i++) {
        payload[i] = (byte) byteRef(w, i);
      }
      check(Addr.sumBytes(payload, 100, 2048) == sumRef(w, 100, 2048),
          "w31: addr static sum");
      // The needle value generally occurs before index 2000 in random bytes;
      // assert the true first occurrence, computed with the same inline
      // scalar loop the native scan checks use.
      int staticWant = -1;
      for (int i = 0; i < 2048; i++) {
        if (payload[100 + i] == payload[2000]) {
          staticWant = i;
          break;
        }
      }
      check(Addr.indexOfByte(payload, 100, 2048, payload[2000]) == staticWant,
          "w31: addr static scan");
    }
    // Dual-mode subprocess proof: default (scalar) vs incubator (vector).
    vectorProbeGates();
  }

  /** Fixed workload checksum shared by the probe and the parent oracle. */
  static String probeChecksum() {
    long[] w = randWords(600, 0xDEC0DE5L);
    long sum = ghcjvm.rts.ByteArray.sumUnsignedBytes(w, 3, 4097);
    int scan = ghcjvm.rts.ByteArray.scanByte(w, 3, 4097, (byte) 0x5A);
    long pop = ghcjvm.rts.ByteArray.popCountWords(w, 1, 257);
    long[] d = new long[300];
    ghcjvm.rts.ByteArray.xorWords(d, 0, w, 0, w, 100, 200);
    long x = 0;
    for (long v : d) {
      x ^= v;
    }
    return "SUM=" + sum + " SCAN=" + scan + " POP=" + pop + " XOR=" + x;
  }

  /** Subprocess entry: prints VECTOR=ACTIVE|INACTIVE plus the checksum. */
  public static final class Probe {
    public static void main(String[] a) throws Exception {
      boolean active = false;
      try {
        Class<?> sc = Class.forName("ghcjvm.rts.SimdVectorOps");
        java.lang.reflect.Method m = sc.getDeclaredMethod("isVectorModuleActive");
        m.setAccessible(true);
        active = (Boolean) m.invoke(null);
      } catch (Throwable t) {
        System.out.println("PROBE-REFLECT-FAIL " + t);
      }
      System.out.println("VECTOR=" + (active ? "ACTIVE" : "INACTIVE"));
      System.out.println(probeChecksum());
    }
  }

  private static void vectorProbeGates() throws Exception {
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String cp = System.getProperty("java.class.path");
    String want = probeChecksum();
    // Default mode: no incubator modules, scalar kernels, no JVM warning.
    ProcessBuilder def = new ProcessBuilder(javaBin, "-cp", cp,
        "ghcjvm.compiler.Wave31SimdAndDevirtCheck$Probe");
    def.redirectErrorStream(false);
    Process p = def.start();
    String out = new String(p.getInputStream().readAllBytes());
    String err = new String(p.getErrorStream().readAllBytes());
    int st = p.waitFor();
    check(st == 0, "w31: default probe exits 0 (st=" + st + ")");
    check(out.contains("VECTOR=INACTIVE"), "w31: default probe is scalar: " + out.trim());
    check(out.contains(want), "w31: default probe bit-identical: " + out.trim());
    check(!err.contains("WARNING: Using incubator modules"),
        "w31: default stderr has no incubator WARNING");
    // Vector mode: the incubator module activates the reflective MethodHandle kernels.
    ProcessBuilder vec = new ProcessBuilder(javaBin, "--add-modules=jdk.incubator.vector",
        "-cp", cp, "ghcjvm.compiler.Wave31SimdAndDevirtCheck$Probe");
    vec.redirectErrorStream(false);
    Process q = vec.start();
    String vout = new String(q.getInputStream().readAllBytes());
    String verr = new String(q.getErrorStream().readAllBytes());
    int vst = q.waitFor();
    check(vst == 0, "w31: vector probe exits 0 (st=" + vst + " err=" + verr.trim() + ")");
    check(vout.contains("VECTOR=ACTIVE"), "w31: vector probe activates: " + vout.trim());
    check(vout.contains(want), "w31: vector probe bit-identical: " + vout.trim());
    // S2-1: 64 MiB of 0xFF sums to 17_112_760_320 exactly under the vector path.
    ProcessBuilder big = new ProcessBuilder(javaBin, "--add-modules=jdk.incubator.vector",
        "-cp", cp, "ghcjvm.compiler.Wave31SimdAndDevirtCheck$ProbeBig");
    big.redirectErrorStream(false);
    Process b = big.start();
    String bout = new String(b.getInputStream().readAllBytes());
    String berr = new String(b.getErrorStream().readAllBytes());
    int bst = b.waitFor();
    check(bst == 0, "w31 S2-1: big probe exits 0 (st=" + bst + " err=" + berr.trim() + ")");
    check(bout.contains("BIGSUM=17112760320"),
        "w31 S2-1: 64MiB 0xFF vector sum exact: " + bout.trim());
    check(bout.contains("BIGVEC=ACTIVE"), "w31 S2-1: big probe ran vectorized");
  }

  /** Subprocess entry: 64 MiB {@code 0xFF} sum under the active kernel. */
  public static final class ProbeBig {
    public static void main(String[] a) throws Exception {
      boolean active = false;
      try {
        Class<?> sc = Class.forName("ghcjvm.rts.SimdVectorOps");
        java.lang.reflect.Method m = sc.getDeclaredMethod("isVectorModuleActive");
        m.setAccessible(true);
        active = (Boolean) m.invoke(null);
      } catch (Throwable t) {
        System.out.println("PROBE-REFLECT-FAIL " + t);
      }
      System.out.println("BIGVEC=" + (active ? "ACTIVE" : "INACTIVE"));
      long[] w = new long[8 * 1024 * 1024];
      java.util.Arrays.fill(w, -1L);
      System.out.println("BIGSUM=" + ghcjvm.rts.ByteArray.sumUnsignedBytes(w, 0, 67108864));
    }
  }

  private static void pillar2Regression() throws Exception {
    // --- S2-1 (scalar side): 64 MiB of 0xFF is 17_112_760_320 bit-identically.
    {
      long[] w = new long[8 * 1024 * 1024];
      java.util.Arrays.fill(w, -1L);
      check(ghcjvm.rts.ByteArray.sumUnsignedBytes(w, 0, 67108864) == 17_112_760_320L,
          "w31 S2-1: 64MiB 0xFF scalar sum exact");
    }
    // --- S2-3: overlapping xorWords runs lane-by-lane in index order.
    {
      for (int n : new int[] {1, 7, 8, 64, 257}) {
        long[] live = randWords(n + 4, 0xE0E0L + n);
        long[] expect = live.clone();
        ghcjvm.rts.ByteArray.xorWords(live, 1, live, 0, live, 1, n);
        for (int i = 0; i < n; i++) {
          expect[1 + i] = expect[1 + i] ^ expect[i];
        }
        check(java.util.Arrays.equals(live, expect),
            "w31 S2-3: overlapping xorWords n=" + n);
      }
    }
    // --- S2-3: ByteArray.elemIndex across the 64-byte vector threshold.
    // len 63 stays on the SWAR tier, len 64 routes to SimdVectorOps; both
    // report the hit relative to off, so the convention must agree exactly.
    {
      for (int len : new int[] {63, 64}) {
        ghcjvm.rts.ByteArray ba = new ghcjvm.rts.ByteArray(len + 16);
        for (int i = 0; i < len + 16; i++) {
          ba.writeInt8(i, (byte) 0x11);
        }
        byte needle = (byte) 0x5A;
        ba.writeInt8(5 + 7, needle);
        ba.writeInt8(5 + 40, needle);
        check(ba.elemIndex(5, len, needle) == 7,
            "w31 S2-3: elemIndex off=5 len=" + len + " (got=" + ba.elemIndex(5, len, needle)
                + " want=7)");
        check(ba.elemIndex(5, len, (byte) 0x5B) == scanRefWindow(ba, 5, len, (byte) 0x5B),
            "w31 S2-3: elemIndex absent-needle len=" + len);
      }
    }
    // --- S2-3: Addr.indexOfByte finds 0xFF in an unaligned native tail.
    {
      try (NativeSegment seg = new NativeSegment(4096)) {
        for (int i = 0; i < 4096; i++) {
          seg.setByte(i, (byte) 0x00);
        }
        seg.setByte(4095, (byte) 0xFF);
        check(Addr.indexOfByte(seg, 3, 4093, (byte) 0xFF) == 4092,
            "w31 S2-3: native unaligned-tail 0xFF (got="
                + Addr.indexOfByte(seg, 3, 4093, (byte) 0xFF) + ")");
        check(Addr.indexOfByte(seg, 3, 4092, (byte) 0xFF) == -1,
            "w31 S2-3: native needle outside span stays -1");
      }
    }
    // --- S2-3: Addr.sumBytes(base = 3, len = 4096) on a NATIVE segment.
    {
      try (NativeSegment seg = new NativeSegment(8192)) {
        long want = 0;
        for (int i = 0; i < 4096; i++) {
          byte v = (byte) (i * 17 + 3);
          seg.setByte(3 + i, v);
          want += v & 0xFFL;
        }
        check(Addr.sumBytes(seg, 3, 4096) == want,
            "w31 S2-3: native sumBytes base=3 len=4096 (got=" + Addr.sumBytes(seg, 3, 4096)
                + " want=" + want + ")");
      }
    }
  }

  private static int scanRefWindow(ghcjvm.rts.ByteArray ba, int off, int len, byte needle)
      throws Exception {
    // Independent scalar oracle: read back through the public indexed lane.
    for (int i = 0; i < len; i++) {
      if (ba.readInt8(off + i) == needle) {
        return i;
      }
    }
    return -1;
  }

  // ----------------------------------------------- Pillar 3: higher-order HO

  private static final String M3 = "M31H";

  private record Ctors3(Ident nil, Ident cons, Ident ihash, Map<String, Constructor> table) {}

  private static Ctors3 ctors3() {
    Ident nil = conIdent(M3, "Nil");
    Ident cons = conIdent(M3, "Cons");
    Ident ihash = ihashIdent();
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(nil.key(), new Constructor(nil, null, 0, 0, List.of(), null));
    table.put(cons.key(), new Constructor(cons, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null));
    table.put(ihash.key(), new Constructor(ihash, null, 1, 1, List.of(Rep.INT), null));
    return new Ctors3(nil, cons, ihash, table);
  }

  /** {@code sumBox1 n}: 1-word recursive worker allocating an {@code I#} per step. */
  private static Bind sumBox1Bind(Ctors3 ct) {
    Ident self = gid(M3, "sumBox1");
    Ident n = lid("h3n");
    Ident c = lid("h3c");
    Ident tmp = lid("h3tmp");
    Ident b = lid("h3b");
    Ident v = lid("h3v");
    Ident n1 = lid("h3n1");
    Ident s = lid("h3s");
    // Tail: {@code case sumBox1 n1 of s -> v +# s} (non-tail self edge).
    Expr tail = new CaseE(
        new App(self, List.of(new VarArg(n1))), localBinder(s, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(v), new VarArg(s)), INT, null))));
    Expr unbox = new CaseE(new App(tmp, List.of()), localBinder(b, LIFTED), alg(),
        List.of(new Alt("data", ct.ihash(), null, List.of(localBinder(v, INT)),
            new CaseE(
                new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
                    INT, null),
                localBinder(n1, INT), primInt(),
                List.of(new Alt("default", null, null, List.of(), tail))))));
    Expr body = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new LetE(false, false,
                    List.of(new Bind(localBinder(tmp, LIFTED),
                        new ConRhs("none", ct.ihash(), List.of(new VarArg(n)), List.of()))),
                    unbox))));
    return fun(self, List.of(localBinder(n, INT)), INT, body);
  }

  /** {@code lastCons xs}: 1-ref recursive worker returning the last cell. */
  private static Bind lastConsBind(Ctors3 ct) {
    Ident self = gid(M3, "lastCons");
    Ident xs = lid("h3xs");
    Ident b = lid("h3b");
    Ident h = lid("h3h");
    Ident t = lid("h3t");
    Ident b2 = lid("h3b2");
    Ident h2 = lid("h3h2");
    Ident t2 = lid("h3t2");
    Expr body = new CaseE(new App(xs, List.of()), localBinder(b, LIFTED), alg(),
        List.of(
            new Alt("data", ct.cons(), null,
                List.of(localBinder(h, INT), localBinder(t, LIFTED)),
                new CaseE(new App(t, List.of()), localBinder(b2, LIFTED), alg(),
                    List.of(
                        new Alt("data", ct.nil(), null, List.of(), new App(xs, List.of())),
                        new Alt("data", ct.cons(), null,
                            List.of(localBinder(h2, INT), localBinder(t2, LIFTED)),
                            new App(self, List.of(new VarArg(t))))))),
            new Alt("data", ct.nil(), null, List.of(), new App(xs, List.of()))));
    return fun(self, List.of(localBinder(xs, LIFTED)), LIFTED, body);
  }

  /**
   * {@code foldW f xs acc}: recursive worker with the higher-order call in
   * {@code CaseE}-scrutinee (word) position.
   */
  private static Bind foldWBind(Ctors3 ct, String name) {
    Ident self = gid(M3, name);
    Ident f = lid("h3f");
    Ident xs = lid("h3xs2");
    Ident acc = lid("h3a");
    Ident b = lid("h3b3");
    Ident hh = lid("h3hh");
    Ident tt = lid("h3tt");
    Ident r = lid("h3fr");
    Ident a1 = lid("h3a1");
    Expr step = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(r)), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(self, List.of(new VarArg(f), new VarArg(tt), new VarArg(a1))))));
    Expr call = new CaseE(new App(f, List.of(new VarArg(hh))), localBinder(r, INT),
        primInt(), List.of(new Alt("default", null, null, List.of(), step)));
    Expr body = new CaseE(new App(xs, List.of()), localBinder(b, LIFTED), alg(),
        List.of(
            new Alt("data", ct.cons(), null,
                List.of(localBinder(hh, INT), localBinder(tt, LIFTED)), call),
            new Alt("data", ct.nil(), null, List.of(), new App(acc, List.of()))));
    return fun(self,
        List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED), localBinder(acc, INT)),
        INT, body);
  }

  /** Barrier variant of {@code foldW}: a replay-barrier primop in the nil arm. */
  private static Bind foldWBarrierBind(Ctors3 ct) {
    Ident self = gid(M3, "foldWb");
    Ident f = lid("h3fb");
    Ident xs = lid("h3xsb");
    Ident acc = lid("h3ab");
    Ident b = lid("h3bb");
    Ident hh = lid("h3hhb");
    Ident tt = lid("h3ttb");
    Ident r = lid("h3rb");
    Ident a1 = lid("h3a1b");
    Ident u = lid("h3ub");
    Expr step = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(r)), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(self, List.of(new VarArg(f), new VarArg(tt), new VarArg(a1))))));
    Expr call = new CaseE(new App(f, List.of(new VarArg(hh))), localBinder(r, INT),
        primInt(), List.of(new Alt("default", null, null, List.of(), step)));
    // The barrier op sits in the nil arm: scrutinee devirtualization must
    // refuse this whole worker (fail-closed) even though the HO site matches.
    Expr nilArm = new CaseE(
        new OpE(primop("newByteArray#"), List.of(new LitArg(intLit("8"))), INT, null),
        localBinder(u, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), new App(acc, List.of()))));
    Expr body = new CaseE(new App(xs, List.of()), localBinder(b, LIFTED), alg(),
        List.of(
            new Alt("data", ct.cons(), null,
                List.of(localBinder(hh, INT), localBinder(tt, LIFTED)), call),
            new Alt("data", ct.nil(), null, List.of(), nilArm)));
    return fun(self,
        List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED), localBinder(acc, INT)),
        INT, body);
  }

  /** {@code retF f n}: recursive worker with the HO call in tail (word) position. */
  private static Bind retFBind() {
    Ident self = gid(M3, "retF");
    Ident f = lid("h3rf");
    Ident n = lid("h3rn");
    Ident b = lid("h3rb2");
    Ident n1 = lid("h3rn1");
    Expr rec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(self, List.of(new VarArg(f), new VarArg(n1))))));
    Expr body = new CaseE(new App(n, List.of()), localBinder(b, INT), primInt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(),
                new App(f, List.of(new LitArg(intLit("9"))))),
            new Alt("default", null, null, List.of(), rec)));
    return fun(self, List.of(localBinder(f, LIFTED), localBinder(n, INT)), INT, body);
  }

  /** {@code lastHeadR f xs}: recursive worker, HO call in scrutinee (ref) position. */
  private static Bind lastHeadRBind(Ctors3 ct) {
    Ident self = gid(M3, "lastHeadR");
    Ident f = lid("h3lf");
    Ident xs = lid("h3lxs");
    Ident b = lid("h3lb");
    Ident hh = lid("h3lhh");
    Ident tt = lid("h3ltt");
    Ident hh2 = lid("h3lhh2");
    Ident tt2 = lid("h3ltt2");
    Ident b2 = lid("h3lb2");
    // Ref-scrutinee HO site plus self-recursion through the miss arm.
    Expr onCons = new CaseE(new App(f, List.of(new VarArg(tt))), localBinder(b2, LIFTED),
        alg(),
        List.of(
            new Alt("data", ct.cons(), null,
                List.of(localBinder(hh2, INT), localBinder(tt2, LIFTED)),
                new App(hh2, List.of())),
            new Alt("data", ct.nil(), null, List.of(),
                new App(self, List.of(new VarArg(f), new VarArg(tt))))));
    Expr body = new CaseE(new App(xs, List.of()), localBinder(b, LIFTED), alg(),
        List.of(
            new Alt("data", ct.cons(), null,
                List.of(localBinder(hh, INT), localBinder(tt, LIFTED)), onCons),
            new Alt("data", ct.nil(), null, List.of(), new LitE(intLit("-1")))));
    return fun(self, List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED)), INT, body);
  }

  /**
   * {@code retR f xs}: recursive worker with the HO call in tail (ref)
   * position. Like {@link #lastConsBind}, the recursion descends to the
   * last cell and applies {@code f} to that cell (empty input applies
   * {@code f} to {@code Nil}, keeping the worker total).
   */
  private static Bind retRBind(Ctors3 ct) {
    Ident self = gid(M3, "retR");
    Ident f = lid("h3rrf");
    Ident xs = lid("h3rxs");
    Ident b = lid("h3rrb");
    Ident hh = lid("h3rrh");
    Ident tt = lid("h3rrt");
    Ident b2 = lid("h3rrb2");
    Ident h2 = lid("h3rrh2");
    Ident t2 = lid("h3rrt2");
    Expr body = new CaseE(new App(xs, List.of()), localBinder(b, LIFTED), alg(),
        List.of(
            new Alt("data", ct.nil(), null, List.of(), new App(f, List.of(new VarArg(xs)))),
            new Alt("data", ct.cons(), null,
                List.of(localBinder(hh, INT), localBinder(tt, LIFTED)),
                new CaseE(new App(tt, List.of()), localBinder(b2, LIFTED), alg(),
                    List.of(
                        new Alt("data", ct.nil(), null, List.of(),
                            new App(f, List.of(new VarArg(xs)))),
                        new Alt("data", ct.cons(), null,
                            List.of(localBinder(h2, INT), localBinder(t2, LIFTED)),
                            new App(self, List.of(new VarArg(f), new VarArg(tt)))))))));
    return fun(self, List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED)), LIFTED, body);
  }

  private static Bind driver(String goName, String target, List<Binder> formals,
      List<Arg> args, List<Rep> typeReps) {
    Ident go = gid(M3, goName);
    Ident tgt = gid(M3, target);
    Ident r = lid("h3go" + goName);
    AltType at = typeReps.size() == 1 && typeReps.get(0) == Rep.INT ? primInt() : alg();
    List<Rep> lane = typeReps.size() == 1 && typeReps.get(0) == Rep.INT ? INT : LIFTED;
    Expr body = new CaseE(new App(tgt, args), localBinder(r, lane), at,
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, formals, typeReps, body);
  }

  private static List<Bind> module3Binds(Ctors3 ct, boolean withBarrier) {
    Ident f = lid("h3df");
    Ident xs = lid("h3dxs");
    Ident acc = lid("h3dacc");
    Ident n = lid("h3dn");
    List<Bind> binds = new ArrayList<>();
    binds.add(sumBox1Bind(ct));
    binds.add(lastConsBind(ct));
    binds.add(foldWBind(ct, "foldW"));
    binds.add(retFBind());
    binds.add(lastHeadRBind(ct));
    binds.add(retRBind(ct));
    if (withBarrier) {
      binds.add(foldWBarrierBind(ct));
    }
    binds.add(driver("goFoldW", "foldW",
        List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED), localBinder(acc, INT)),
        List.of(new VarArg(f), new VarArg(xs), new VarArg(acc)), INT));
    binds.add(driver("goRetF", "retF",
        List.of(localBinder(f, LIFTED), localBinder(n, INT)),
        List.of(new VarArg(f), new VarArg(n)), INT));
    binds.add(driver("goLastHeadR", "lastHeadR",
        List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED)),
        List.of(new VarArg(f), new VarArg(xs)), INT));
    binds.add(driver("goRetR", "retR",
        List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED)),
        List.of(new VarArg(f), new VarArg(xs)), LIFTED));
    return binds;
  }

  private record Verdicts3(Map<String, JvmDirectWorkerLowering.Verdict> direct,
      Map<String, PureWorkerLowering.Verdict> pure) {}

  private static Verdicts3 verdictsOf3(List<Bind> binds, Ctors3 ct) {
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
          Constructor kc = ct.table().get(key);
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
    JvmDirectWorkerLowering.Analysis analysis = JvmDirectWorkerLowering.analyze(topFns, allRhs,
        key -> {
          Constructor kc = ct.table().get(key);
          return kc == null ? null : kc.fieldReps();
        },
        key -> {
          Constructor kc = ct.table().get(key);
          return kc != null && "tuple".equals(kc.unboxed());
        }, k -> false,
        k -> pure.getOrDefault(k, PureWorkerLowering.Verdict.NONE).pureRec(), pure, pureCalled,
        staticRefs);
    return new Verdicts3(analysis.verdicts(), pure);
  }

  private static Info nilInfo() {
    return Info.constructor(M3 + ":Nil", 0, new byte[0]);
  }

  private static Info consInfo() {
    return Info.constructor(M3 + ":Cons", 1, new byte[] {Abi.REP_WORD, Abi.REP_REF});
  }

  private static Object nilV() {
    return Con.make(nilInfo(), new long[0], new Object[0]);
  }

  private static Object consV(long x, Object xs) {
    return Con.make(consInfo(), new long[] {x}, new Object[] {xs});
  }

  private static Object listV(long from, long to) {
    Object acc = nilV();
    for (long v = to; v >= from; v--) {
      acc = consV(v, acc);
    }
    return acc;
  }

  private static long sumBox1Ref(long n) {
    return n * (n + 1) / 2;
  }

  private static long foldWRef(Object xs, long acc) {
    Object cur = xs;
    while (cur instanceof Con c && c.tag() == 1) {
      long h = c.word(0);
      acc += sumBox1Ref(h);
      cur = c.ref(0);
    }
    return acc;
  }

  private static long lastHeadRef(Object xs) {
    if (!(xs instanceof Con c) || c.tag() != 1) {
      return -1;
    }
    Object t = c.ref(0);
    Object last = lastConsRef(t);
    if (!(last instanceof Con lc) || lc.tag() != 1) {
      return -1;
    }
    return lc.word(0);
  }

  private static Object lastConsRef(Object xs) {
    Object cur = xs;
    while (cur instanceof Con c && c.tag() == 1) {
      Object t = c.ref(0);
      if (!(t instanceof Con tc) || tc.tag() != 1) {
        return cur;
      }
      cur = t;
    }
    return xs;
  }

  /** A hand-written evaluating thunk (ForceOnce-style): entered once, delivers a value. */
  private static final class PapThunk extends ghcjvm.rts.Code {
    final Info self = Info.thunk(this, 0, "w31ho");
    final Object value;

    PapThunk(Object value) {
      this.value = value;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void pillar3HigherOrder() throws Exception {
    Ctors3 ct = ctors3();
    // --- replay-gate units: barrier names, nesting, and the kill-switch.
    check(JvmDirectSupport.HO_DEVIRT_PROPERTY.equals("ghcjvm.jvmDirect.hoDevirt"),
        "w31: runtime and compiler share the hoDevirt property");
    java.util.Set<String> safe = JvmDirectWorkerLowering.HO_REPLAY_SAFE_PRIMOPS;
    boolean admitsPure = true;
    for (String op : List.of("+#", "-#", "==#", "<#", "<=#", "compareByteArrays#",
        "sizeofMutableByteArray#", "tagToEnum#", "dataToTagSmall#")) {
      admitsPure &= safe.contains(op);
    }
    check(admitsPure, "w31: HO_REPLAY_SAFE_PRIMOPS admits the pure read/arithmetic vocabulary");
    boolean refusesEffects = true;
    for (String op : List.of("newByteArray#", "writeWord8Array#", "writeInt8Array#",
        "writeIntArray#", "setByteArray#", "copyByteArray#", "copyMutableByteArray#",
        "unsafeFreezeByteArray#")) {
      refusesEffects &= !safe.contains(op);
    }
    check(refusesEffects, "w31: HO_REPLAY_SAFE_PRIMOPS refuses mutation/allocation/copy");
    check(JvmDirectWorkerLowering.hoDevirtEnabled(), "w31: hoDevirt on by default");
    check(JvmDirectSupport.hoDevirtEnabled(), "w31: runtime hoDevirt on by default");
    boolean pureClean = !JvmDirectWorkerLowering.hasHoBarrier(
        new OpE(primop("+#"), List.of(), INT, null));
    check(pureClean, "w31: pure body has no HO barrier");
    boolean nestedBarrier = JvmDirectWorkerLowering.hasHoBarrier(new CaseE(
        new OpE(primop("+#"), List.of(), INT, null), localBinder(lid("h3q"), INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("writeWord8Array#"), List.of(), INT, null)))));
    check(nestedBarrier, "w31: nested barrier op detected (fail-closed input)");
    for (String op : List.of("newByteArray#", "writeWord8Array#", "writeInt8Array#",
        "copyByteArray#", "copyMutableByteArray#", "unsafeFreezeByteArray#")) {
      check(JvmDirectWorkerLowering.hasHoBarrier(
          new OpE(primop(op), List.of(), INT, null)), "w31: barrier detected: " + op);
    }

    // --- admission differential: clean workers admit, the barrier worker refuses.
    List<Bind> binds = module3Binds(ct, true);
    Verdicts3 v = verdictsOf3(binds, ct);
    for (String name : new String[] {"sumBox1", "lastCons", "foldW", "retF", "lastHeadR",
        "retR"}) {
      String key = gid(M3, name).key();
      check(v.direct().getOrDefault(key,
          JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
          "w31: admit " + name + " to $jvmDirect");
      check(!v.pure().getOrDefault(key,
          PureWorkerLowering.Verdict.NONE).pureRec(),
          "w31: $pureRec refuses " + name);
    }
    for (String name : new String[] {"goFoldW", "goRetF", "goLastHeadR", "goRetR"}) {
      String key = gid(M3, name).key();
      check(!v.direct().getOrDefault(key,
          JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
          "w31: driver " + name + " stays eager");
    }
    check(!v.direct().getOrDefault(gid(M3, "foldWb").key(),
        JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
        "w31: barrier worker foldWb refused $jvmDirect (replay fail-closed)");

    // --- kill-switch analysis gate: toggle off refuses every HO worker.
    // The runtime caches its bit at class init (a mid-run flip cannot
    // half-enable devirtualization); the compiler side re-reads per
    // analysis, so mid-run the verdicts still refuse while the runtime bit
    // stays put. The switch takes effect at JVM start.
    String prop = "ghcjvm.jvmDirect.hoDevirt";
    String saved = System.getProperty(prop);
    System.setProperty(prop, "false");
    try {
      check(!JvmDirectWorkerLowering.hoDevirtEnabled(), "w31: kill-switch disables lowering");
      check(JvmDirectSupport.hoDevirtEnabled(),
          "w31: runtime bit immutable mid-run (cached at class init)");
      Verdicts3 off = verdictsOf3(module3Binds(ct, false), ct);
      boolean allOff = true;
      for (String name : new String[] {"foldW", "retF", "lastHeadR", "retR"}) {
        allOff &= !off.direct().getOrDefault(gid(M3, name).key(),
            JvmDirectWorkerLowering.Verdict.NONE).jvmDirect();
      }
      check(allOff, "w31: kill-switch refuses every HO worker");
    } finally {
      if (saved == null) {
        System.clearProperty(prop);
      } else {
        System.setProperty(prop, saved);
      }
    }
    check(JvmDirectWorkerLowering.hoDevirtEnabled(), "w31: hoDevirt restored");

    // --- emission: clean module compiles, checks, and devirtualizes HO sites.
    Compiled c = compileDoc(docOf(M3, module3Binds(ct, false), ct.table()));
    checkLoader(c, "w31 HO module");
    List<MethodModel> workers = jvmDirectMethods(c.bytes());
    check(workers.size() == 6, "w31: six $jvmDirect workers (n=" + workers.size() + ")");
    // Per-worker resolve-before-call pairing: every worker that invokes a
    // hoCall lane first resolves its target via resolveHo. Pure callee
    // workers (sumBox1/lastCons) contain no dynamic HO site, so they bind
    // at runtime through other workers' resolveHo instead of their own.
    boolean devirtSites = true;
    for (MethodModel m : workers) {
      boolean callsHo = methodInvokes(m, "ghcjvm/rts/JvmDirectSupport", "hoCallW")
          | methodInvokes(m, "ghcjvm/rts/JvmDirectSupport", "hoCallR");
      boolean resolves = methodInvokes(m, "ghcjvm/rts/JvmDirectSupport", "resolveHo");
      devirtSites &= !callsHo || resolves;
    }
    check(devirtSites, "w31: every worker resolves its HO target via resolveHo");
    boolean callSites = false;
    for (MethodModel m : workers) {
      callSites |= methodInvokes(m, "ghcjvm/rts/JvmDirectSupport", "hoCallW")
          | methodInvokes(m, "ghcjvm/rts/JvmDirectSupport", "hoCallR");
    }
    check(callSites, "w31: workers invoke the hoCall lane helpers");

    // --- direct runtime gates: resolve + call on capable callees, bounce otherwise.
    Info sumBox1Info = linkEntry(c, M3, "sumBox1", 1, List.of("int"), List.of("int"));
    Info lastConsInfo =
        linkEntry(c, M3, "lastCons", 1, List.of("lifted"), List.of("lifted"));
    Pap papW = new Pap.C0(sumBox1Info, 1);
    Pap papR = new Pap.C0(lastConsInfo, 1);
    check(JvmDirectSupport.resolveHo(null, 0, 1, true) == null, "w31: resolveHo null bounces");
    check(JvmDirectSupport.resolveHo(new Object(), 0, 1, true) == null,
        "w31: resolveHo non-closure bounces");
    check(JvmDirectSupport.resolveHo(papW, 5, 5, true) == null,
        "w31: resolveHo over-wide shape bounces");
    // sumBox1 takes one word argument and returns a word: (nWords=1, nRefs=0).
    Object hW = JvmDirectSupport.resolveHo(papW, 1, 0, true);
    check(hW != null, "w31: resolveHo binds the word worker");
    if (hW != null) {
      // A direct caller supplies a positive speculation budget, exactly
      // like the emitted entry bridges (which pass maxDepth): budget 0
      // means no nested call is allowed, so a recursive worker bounces.
      Fiber fh = new Fiber(1 << 20, 1 << 20, false);
      long hwGot = JvmDirectSupport.hoCallW(hW, fh, 5, JvmDirectSupport.maxDepth());
      check(hwGot == 15, "w31: hoCallW exact (got=" + hwGot + ")");
    }
    Object hR = JvmDirectSupport.resolveHo(papR, 0, 1, false);
    check(hR != null, "w31: resolveHo binds the ref worker");
    if (hR != null) {
      Fiber fh = new Fiber(1 << 20, 1 << 20, false);
      Object last = JvmDirectSupport.hoCallR(hR, fh, listV(1, 5), 0);
      check(last instanceof Con lc && lc.tag() == 1 && lc.word(0) == 5,
          "w31: hoCallR returns the last cell");
    }
    Thunk lazyW = new Thunk(new PapThunk(papW).self, new long[0], new Object[0]);
    check(JvmDirectSupport.resolveHo(lazyW, 0, 1, true) == null,
        "w31: resolveHo unevaluated thunk bounces");

    // --- end-to-end: exact on capable callees, exact on the thunk bounce.
    for (long n : new long[] {0, 1, 5, 40}) {
      Fiber got = runEntry(c, M3, "goRetF", 2, List.of("lifted", "int"), List.of("int"),
          new long[] {n}, new Object[] {papW}, 1 << 20, 1 << 20);
      check(got.w[0] == 45, "w31: retF devirt n=" + n + " (got=" + got.w[0] + ")");
    }
    Object xs = listV(1, 6);
    Fiber fw = runEntry(c, M3, "goFoldW", 3, List.of("lifted", "lifted", "int"),
        List.of("int"), new long[] {10}, new Object[] {papW, xs}, 1 << 20, 1 << 20);
    check(fw.w[0] == foldWRef(xs, 10), "w31: foldW devirt exact (got=" + fw.w[0] + ")");
    Fiber lh = runEntry(c, M3, "goLastHeadR", 2, List.of("lifted", "lifted"),
        List.of("int"), new long[0], new Object[] {papR, xs}, 1 << 20, 1 << 20);
    check(lh.w[0] == lastHeadRef(xs), "w31: lastHeadR devirt exact (got=" + lh.w[0] + ")");
    Fiber rr = runEntry(c, M3, "goRetR", 2, List.of("lifted", "lifted"),
        List.of("lifted"), new long[0], new Object[] {papR, xs}, 1 << 20, 1 << 20);
    check(rr.r[0] instanceof Con rc && rc.tag() == 1 && rc.word(0) == 6,
        "w31: retR devirt returns the last cell");
    Thunk lazyR = new Thunk(new PapThunk(papR).self, new long[0], new Object[0]);
    Thunk lazyW2 = new Thunk(new PapThunk(papW).self, new long[0], new Object[0]);
    Fiber bw = runEntry(c, M3, "goFoldW", 3, List.of("lifted", "lifted", "int"),
        List.of("int"), new long[] {10}, new Object[] {lazyW2, xs}, 1 << 20, 1 << 20);
    check(bw.w[0] == foldWRef(xs, 10), "w31: foldW thunk bounce exact (got=" + bw.w[0] + ")");
    Fiber br = runEntry(c, M3, "goRetR", 2, List.of("lifted", "lifted"),
        List.of("lifted"), new long[0], new Object[] {lazyR, xs}, 1 << 20, 1 << 20);
    check(br.r[0] instanceof Con bc && bc.tag() == 1 && bc.word(0) == 6,
        "w31: retR thunk bounce exact");
    check(bw.framesPushed > fw.framesPushed,
        "w31: bounce takes the explicit stack (frames " + bw.framesPushed + " > "
            + fw.framesPushed + ")");

    // --- kill-switch legacy run: same outputs with devirtualization off.
    System.setProperty(prop, "false");
    try {
      Compiled legacy = compileDoc(docOf(M3, module3Binds(ct, false), ct.table()));
      checkLoader(legacy, "w31 HO legacy module");
      Info lsum = linkEntry(legacy, M3, "sumBox1", 1, List.of("int"), List.of("int"));
      Fiber lw = runEntry(legacy, M3, "goFoldW", 3, List.of("lifted", "lifted", "int"),
          List.of("int"), new long[] {10}, new Object[] {new Pap.C0(lsum, 1), xs},
          1 << 20, 1 << 20);
      check(lw.w[0] == foldWRef(xs, 10), "w31: kill-switch legacy run exact");
      boolean noDevirt = true;
      for (MethodModel m : jvmDirectMethods(legacy.bytes())) {
        noDevirt &= !methodInvokes(m, "ghcjvm/rts/JvmDirectSupport", "resolveHo");
      }
      check(noDevirt, "w31: kill-switch emits zero HO devirtualization");
    } finally {
      if (saved == null) {
        System.clearProperty(prop);
      } else {
        System.setProperty(prop, saved);
      }
    }
  }

  // -------------------------------------------- Pillar 3 regression probes

  private static Ctors3 ctorsA() {
    Ident nil = conIdent("M31A", "Nil");
    Ident cons = conIdent("M31A", "Cons");
    Ident ihash = ihashIdent();
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(nil.key(), new Constructor(nil, null, 0, 0, List.of(), null));
    table.put(cons.key(), new Constructor(cons, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null));
    return new Ctors3(nil, cons, ihash, table);
  }

  /** {@code addAcc a b}: 2-word cyclic worker ({@code WW -> W} callee shape). */
  private static Bind addAccBind(Ctors3 ct) {
    Ident self = gid("M31A", "addAcc");
    Ident a = lid("m1a");
    Ident b = lid("m1b");
    Ident c = lid("m1c");
    Ident a1 = lid("m1a1");
    Ident b1 = lid("m1b1");
    Expr rec = new App(self, List.of(new VarArg(a1), new VarArg(b1)));
    Expr accStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(b), new LitArg(intLit("1"))), INT, null),
        localBinder(b1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr idxStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(a), new LitArg(intLit("1"))), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), accStep)));
    Expr body = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(a), new LitArg(intLit("0"))), INT, null),
        localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(b, List.of())),
            new Alt("default", null, null, List.of(), idxStep)));
    return fun(self, List.of(localBinder(a, INT), localBinder(b, INT)), INT, body);
  }

  /** {@code lastCell a b}: 2-ref cyclic worker ({@code RR -> R} callee shape). */
  private static Bind lastCellBind(Ctors3 ct) {
    Ident self = gid("M31A", "lastCell");
    Ident a = lid("m1ca");
    Ident b = lid("m1cb");
    Ident hd = lid("m1ch");
    Ident tl = lid("m1ct");
    Ident bb = lid("m1cbb");
    Expr body = new CaseE(new App(b, List.of()), localBinder(bb, LIFTED), alg(),
        List.of(
            new Alt("data", ct.nil(), null, List.of(), new App(a, List.of())),
            new Alt("data", ct.cons(), null,
                List.of(localBinder(hd, INT), localBinder(tl, LIFTED)),
                new App(self, List.of(new VarArg(b), new VarArg(tl))))));
    return fun(self, List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED, body);
  }

  private static Ctors3 ctorsB() {
    Ident nil = conIdent("M31B", "Nil");
    Ident cons = conIdent("M31B", "Cons");
    Ident ihash = ihashIdent();
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(nil.key(), new Constructor(nil, null, 0, 0, List.of(), null));
    table.put(cons.key(), new Constructor(cons, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null));
    table.put(ihash.key(), new Constructor(ihash, null, 1, 1, List.of(Rep.INT), null));
    return new Ctors3(nil, cons, ihash, table);
  }

  /** {@code boxW n}: 1-word cyclic worker returning a boxed {@code I#}. */
  private static Bind boxWBind(Ctors3 ct) {
    Ident self = gid("M31B", "boxW");
    Ident n = lid("m2bn");
    Ident c = lid("m2bc");
    Ident n1 = lid("m2bn1");
    Ident boxed = lid("m2bbox");
    Expr idxStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(self, List.of(new VarArg(n1))))));
    Expr litBox = new LetE(false, false,
        List.of(new Bind(localBinder(boxed, LIFTED),
            new ConRhs("none", ct.ihash(), List.of(new LitArg(intLit("0"))), List.of()))),
        new App(boxed, List.of()));
    Expr body = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(c, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), litBox),
            new Alt("default", null, null, List.of(), idxStep)));
    return fun(self, List.of(localBinder(n, INT)), LIFTED, body);
  }

  /**
   * {@code mixR f xs}: recursive worker with a mixed {@code f :: Int# -> Box}
   * call ({@code f h} for word {@code h}) in a ref-result scrutinee. The
   * direction gate must bounce the site (no {@code hoCallW} for a ref lane)
   * while the worker itself stays {@code $jvmDirect} and loads cleanly.
   */
  private static Bind mixRBind(Ctors3 ct) {
    Ident self = gid("M31B", "mixR");
    Ident f = lid("m2mf");
    Ident xs = lid("m2mxs");
    Ident b = lid("m2mb");
    Ident h = lid("m2mh");
    Ident t = lid("m2mt");
    Ident b2 = lid("m2mb2");
    Ident b3 = lid("m2mb3");
    Expr inner2 = new CaseE(new App(t, List.of()), localBinder(b3, LIFTED), alg(),
        List.of(
            new Alt("data", ct.nil(), null, List.of(), new App(b2, List.of())),
            new Alt("data", ct.cons(), null,
                List.of(localBinder(h, INT), localBinder(t, LIFTED)),
                new App(self, List.of(new VarArg(f), new VarArg(t))))));
    // NOTE: the cons arm rebinds h/t; the HO result feeds the nil arm.
    Expr onCons = new CaseE(new App(f, List.of(new VarArg(h))), localBinder(b2, LIFTED),
        alg(), List.of(new Alt("default", null, null, List.of(), inner2)));
    Expr body = new CaseE(new App(xs, List.of()), localBinder(b, LIFTED), alg(),
        List.of(
            new Alt("data", ct.cons(), null,
                List.of(localBinder(h, INT), localBinder(t, LIFTED)), onCons),
            new Alt("data", ct.nil(), null, List.of(), new App(xs, List.of()))));
    return fun(self, List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED)), LIFTED, body);
  }

  private static Bind mixDriver() {
    Ident go = gid("M31B", "goMix");
    Ident tgt = gid("M31B", "mixR");
    Ident f = lid("m2df");
    Ident xs = lid("m2dxs");
    Ident r = lid("m2dr");
    Expr body = new CaseE(new App(tgt, List.of(new VarArg(f), new VarArg(xs))),
        localBinder(r, LIFTED), alg(),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED)), LIFTED, body);
  }

  /**
   * {@code foldWs f xs acc mba st}: {@code foldW} shape with a
   * {@code setByteArray#} replay barrier in the nil arm (M4: scrutinee-site
   * barrier refuses HO devirt).
   */
  private static Bind foldWsBind(Ctors3 ct) {
    Ident self = gid("M31H", "foldWs");
    Ident f = lid("m4sf");
    Ident xs = lid("m4sxs");
    Ident acc = lid("m4sa");
    Ident mba = lid("m4smba");
    Ident st = lid("m4sst");
    Ident b = lid("m4sb");
    Ident hh = lid("m4shh");
    Ident tt = lid("m4stt");
    Ident r = lid("m4sr");
    Ident a1 = lid("m4sa1");
    Ident u = lid("m4su");
    Expr step = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(r)), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(self, List.of(new VarArg(f), new VarArg(tt), new VarArg(a1),
                new VarArg(mba), new VarArg(st))))));
    Expr call = new CaseE(new App(f, List.of(new VarArg(hh))), localBinder(r, INT),
        primInt(), List.of(new Alt("default", null, null, List.of(), step)));
    Expr nilArm = new CaseE(
        new OpE(primop("setByteArray#"),
            List.of(new VarArg(mba), new LitArg(intLit("0")), new LitArg(intLit("7")),
                new LitArg(intLit("1")), new VarArg(st)),
            INT, null),
        localBinder(u, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), new App(acc, List.of()))));
    Expr body = new CaseE(new App(xs, List.of()), localBinder(b, LIFTED), alg(),
        List.of(
            new Alt("data", ct.cons(), null,
                List.of(localBinder(hh, INT), localBinder(tt, LIFTED)), call),
            new Alt("data", ct.nil(), null, List.of(), nilArm)));
    return fun(self,
        List.of(localBinder(f, LIFTED), localBinder(xs, LIFTED), localBinder(acc, INT),
            localBinder(mba, List.of(Rep.UNLIFTED)), localBinder(st, List.of(Rep.VOID))),
        INT, body);
  }

  /**
   * {@code retWt f n mba st}: {@code retF} shape with a
   * {@code writeIntArray#} replay barrier ahead of the tail HO call (V2: the
   * barrier gates tail sites too).
   */
  private static Bind retWtBind() {
    Ident self = gid("M31H", "retWt");
    Ident f = lid("m4tf");
    Ident n = lid("m4tn");
    Ident mba = lid("m4tmba");
    Ident st = lid("m4tst");
    Ident b = lid("m4tb");
    Ident n1 = lid("m4tn1");
    Ident u = lid("m4tu");
    Expr baseCall = new CaseE(
        new OpE(primop("writeIntArray#"),
            List.of(new VarArg(mba), new LitArg(intLit("0")), new LitArg(intLit("9")),
                new VarArg(st)),
            INT, null),
        localBinder(u, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(f, List.of(new LitArg(intLit("9")))))));
    Expr rec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(self, List.of(new VarArg(f), new VarArg(n1), new VarArg(mba),
                new VarArg(st))))));
    Expr body = new CaseE(new App(n, List.of()), localBinder(b, INT), primInt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(), baseCall),
            new Alt("default", null, null, List.of(), rec)));
    return fun(self,
        List.of(localBinder(f, LIFTED), localBinder(n, INT),
            localBinder(mba, List.of(Rep.UNLIFTED)), localBinder(st, List.of(Rep.VOID))),
        INT, body);
  }

  private static void pillar3Regression() throws Exception {
    // --- M1: two Pap sections over the SAME callee stay distinct.
    Ctors3 ctA = ctorsA();
    Doc docA = docOf("M31A", List.of(addAccBind(ctA), lastCellBind(ctA)), ctA.table());
    Compiled cA = compileDoc(docA);
    checkLoader(cA, "w31 M1 section-callee module");
    Ctors3 ct = ctors3();
    Compiled c = compileDoc(docOf("M31H", module3Binds(ct, false), ct.table()));
    Info addAccInfo = linkEntry(cA, "M31A", "addAcc", 2, List.of("int", "int"),
        List.of("int"));
    Info lastCellInfo = linkEntry(cA, "M31A", "lastCell", 2, List.of("lifted", "lifted"),
        List.of("lifted"));
    Pap papW1 = new Pap.W1(addAccInfo, 1L, 1);
    Pap papW2 = new Pap.W1(addAccInfo, 2L, 1);
    Object hW1 = JvmDirectSupport.resolveHo(papW1, 1, 0, true);
    Object hW2 = JvmDirectSupport.resolveHo(papW2, 1, 0, true);
    check(hW1 != null && hW2 != null, "w31 M1: both sections resolve");
    check(hW1 != hW2, "w31 M1: each resolution binds a fresh target");
    if (hW1 != null && hW2 != null) {
      Fiber fh = new Fiber(1 << 20, 1 << 20, false);
      check(JvmDirectSupport.hoCallW(hW1, fh, 9, JvmDirectSupport.maxDepth()) == 10,
          "w31 M1: (+# 1#) section exact");
      check(JvmDirectSupport.hoCallW(hW2, fh, 9, JvmDirectSupport.maxDepth()) == 11,
          "w31 M1: (+# 2#) section exact");
    }
    // Same callee through the SAME $jvmDirect HO worker, sequentially.
    for (long n : new long[] {0, 3}) {
      Fiber g1 = runEntry(c, "M31H", "goRetF", 2, List.of("lifted", "int"),
          List.of("int"), new long[] {n}, new Object[] {papW1}, 1 << 20, 1 << 20);
      Fiber g2 = runEntry(c, "M31H", "goRetF", 2, List.of("lifted", "int"),
          List.of("int"), new long[] {n}, new Object[] {papW2}, 1 << 20, 1 << 20);
      check(g1.w[0] + 1 == g2.w[0],
          "w31 M1: sequential sections distinct (n=" + n + ": " + g1.w[0] + " vs "
              + g2.w[0] + ")");
    }
    // Ref-capture equivalents: distinct captures select distinct results.
    Object cellA1 = consV(101, nilV());
    Object cellA2 = consV(202, nilV());
    Pap papR1 = new Pap.R1(lastCellInfo, cellA1, 1);
    Pap papR2 = new Pap.R1(lastCellInfo, cellA2, 1);
    Object hR1 = JvmDirectSupport.resolveHo(papR1, 0, 1, false);
    Object hR2 = JvmDirectSupport.resolveHo(papR2, 0, 1, false);
    check(hR1 != null && hR2 != null, "w31 M1: both ref captures resolve");
    check(hR1 != hR2, "w31 M1: ref resolutions bind fresh targets");
    Fiber fr1 = runEntry(c, "M31H", "goRetR", 2, List.of("lifted", "lifted"),
        List.of("lifted"), new long[0], new Object[] {papR1, nilV()}, 1 << 20, 1 << 20);
    Fiber fr2 = runEntry(c, "M31H", "goRetR", 2, List.of("lifted", "lifted"),
        List.of("lifted"), new long[0], new Object[] {papR2, nilV()}, 1 << 20, 1 << 20);
    check(fr1.r[0] == cellA1 && fr2.r[0] == cellA2 && fr1.r[0] != fr2.r[0],
        "w31 M1: sequential ref captures distinct and exact");

    // --- M2: mixed f :: Int# -> Box in a ref-result scrutinee loads cleanly.
    Ctors3 ctB = ctorsB();
    Doc docB = docOf("M31B", List.of(boxWBind(ctB), mixRBind(ctB), mixDriver()),
        ctB.table());
    Compiled cB = compileDoc(docB);
    checkLoader(cB, "w31 M2 mixed-site module (0 VerifyError)");
    Verdicts3 vb = verdictsOf3(
        List.of(boxWBind(ctB), mixRBind(ctB), mixDriver()), ctB);
    check(!vb.direct().getOrDefault(gid("M31B", "mixR").key(),
        JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
        "w31 M2: mixR refuses $jvmDirect on mixed word-arg/ref-result scrutinee");
    Info boxWInfo = linkEntry(cB, "M31B", "boxW", 1, List.of("int"), List.of("lifted"));
    Pap papBox = new Pap.C0(boxWInfo, 1);
    check(JvmDirectSupport.resolveHo(papBox, 1, 0, false) == null,
        "w31 M2: word-arg/ref-result shape misses (no wrong-helper call)");
    // mixR walks two cells per round and returns the HO result only for a
    // singleton tail: [6] -> I# 0, longer/non-empty -> the nil cell.
    Fiber mb1 = runEntry(cB, "M31B", "goMix", 2, List.of("lifted", "lifted"),
        List.of("lifted"), new long[0], new Object[] {papBox, listV(6, 6)}, 1 << 20,
        1 << 20);
    check(mb1.r[0] instanceof Con mc && mc.tag() == 1 && mc.word(0) == 0,
        "w31 M2: mixed-site singleton run exact");
    Fiber mb = runEntry(cB, "M31B", "goMix", 2, List.of("lifted", "lifted"),
        List.of("lifted"), new long[0], new Object[] {papBox, listV(1, 6)}, 1 << 20,
        1 << 20);
    check(mb.r[0] instanceof Con mn2 && mn2.tag() == 0,
        "w31 M2: mixed-site run exact");
    Fiber mbNil = runEntry(cB, "M31B", "goMix", 2, List.of("lifted", "lifted"),
        List.of("lifted"), new long[0], new Object[] {papBox, nilV()}, 1 << 20, 1 << 20);
    check(mbNil.r[0] instanceof Con mn && mn.tag() == 0,
        "w31 M2: mixed-site nil run exact");

    // --- M3: State#-taking worker, partially applied, is never invoked early.
    ghcjvm.rts.Code stateCode = new ghcjvm.rts.Code() {
      @Override
      public int run(int label, Fiber f) {
        return Abi.RETURN;
      }

      @Override
      public Info info(int label) {
        return null;
      }
    };
    Info stateFun = new Info(stateCode, 0, Abi.FUNCTION, "m3state", 0, 1, 2, 1, 1, 0,
        new byte[0], null);
    Pap partialState = new Pap.R1(stateFun, new Object(), 1);
    check(JvmDirectSupport.resolveHo(partialState, 0, 0, false) == null,
        "w31 M3: partial State# application misses (never invoked early)");
    check(JvmDirectSupport.resolveHo(partialState, 0, 1, false) == null,
        "w31 M3: saturated counts with a void formal still miss");

    // --- M4/V2: effect primops before a scrutinee or tail HO call refuse.
    Ctors3 ct3 = ctors3();
    List<Bind> m4binds = new ArrayList<>(module3Binds(ct3, false));
    Bind foldWs = foldWsBind(ct3);
    Bind retWt = retWtBind();
    m4binds.add(foldWs);
    m4binds.add(retWt);
    if (foldWs.rhs() instanceof Closure fc && retWt.rhs() instanceof Closure rc) {
      check(JvmDirectWorkerLowering.hasHoBarrier(fc.body()),
          "w31 M4: setByteArray# is a replay barrier");
      check(JvmDirectWorkerLowering.hasHoBarrier(rc.body()),
          "w31 V2: writeIntArray# is a replay barrier");
    } else {
      check(false, "w31 M4/V2: barrier workers are closures");
    }
    Verdicts3 v4 = verdictsOf3(m4binds, ct3);
    check(!v4.direct().getOrDefault(gid("M31H", "foldWs").key(),
        JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
        "w31 M4: setByteArray# before a scrutinee HO call refuses HO devirt");
    check(!v4.direct().getOrDefault(gid("M31H", "retWt").key(),
        JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
        "w31 V2: writeIntArray# before a tail HO call refuses HO devirt");
    check(v4.direct().getOrDefault(gid("M31H", "foldW").key(),
        JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
        "w31 M4: clean foldW stays admitted next to refused workers");
  }

  // --------------------------------- W28F: 2-capture Pap devirtualization

  /** {@code f a b x = (x + a) * 33 + b} (non-recursive, arity 3). */
  private static Bind f3Bind() {
    Ident self = gid("M31P", "f");
    Ident a = lid("p2a");
    Ident b = lid("p2b");
    Ident x = lid("p2x");
    Ident t1 = lid("p2t1");
    Ident t2 = lid("p2t2");
    Ident r = lid("p2r");
    Expr done = new App(r, List.of());
    Expr addB = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(t2), new VarArg(b)), INT, null),
        localBinder(r, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), done)));
    Expr mul = new CaseE(
        new OpE(primop("*#"), List.of(new VarArg(t1), new LitArg(intLit("33"))), INT, null),
        localBinder(t2, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), addB)));
    Expr addA = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(a)), INT, null),
        localBinder(t1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), mul)));
    return fun(self,
        List.of(localBinder(a, INT), localBinder(b, INT), localBinder(x, INT)), INT, addA);
  }

  /** {@code goF n acc}: per-step {@code f 7 11 k} call admits {@code f} as a helper. */
  private static Bind goFBind() {
    Ident self = gid("M31P", "goF");
    Ident f = gid("M31P", "f");
    Ident n = lid("p2n");
    Ident acc = lid("p2acc");
    Ident c = lid("p2c");
    Ident n1 = lid("p2n1");
    Ident t = lid("p2t");
    Ident a1 = lid("p2a1");
    Expr rec = new App(self, List.of(new VarArg(n1), new VarArg(a1)));
    Expr accStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(t)), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr tStep = new CaseE(
        new App(f, List.of(new LitArg(intLit("7")), new LitArg(intLit("11")), new VarArg(n))),
        localBinder(t, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), accStep)));
    Expr nStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), tStep)));
    Expr body = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), nStep)));
    return fun(self, List.of(localBinder(n, INT), localBinder(acc, INT)), INT, body);
  }

  /** {@code applyPAP g x = g x} (non-recursive replay-safe HO boundary). */
  private static Bind applyPAPBind() {
    Ident self = gid("M31P", "applyPAP");
    Ident g = lid("p2g");
    Ident x = lid("p2xq");
    return fun(self, List.of(localBinder(g, LIFTED), localBinder(x, INT)), INT,
        new App(g, List.of(new VarArg(x))));
  }

  /** {@code goOpaque f n acc}: opaque kernel applying {@code f} behind {@code applyPAP}. */
  private static Bind goOpaqueBind() {
    Ident self = gid("M31P", "goOpaque");
    Ident ap = gid("M31P", "applyPAP");
    Ident f = lid("p2of");
    Ident n = lid("p2on");
    Ident acc = lid("p2oacc");
    Ident c = lid("p2oc");
    Ident n1 = lid("p2on1");
    Ident t = lid("p2ot");
    Ident a1 = lid("p2oa1");
    Expr rec = new App(self, List.of(new VarArg(f), new VarArg(n1), new VarArg(a1)));
    Expr accStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(t)), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr tStep = new CaseE(
        new App(ap, List.of(new VarArg(f), new VarArg(n))),
        localBinder(t, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), accStep)));
    Expr nStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), tStep)));
    Expr body = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), nStep)));
    return fun(self,
        List.of(localBinder(f, LIFTED), localBinder(n, INT), localBinder(acc, INT)), INT, body);
  }

  /** {@code sel3 a b c = c} (non-recursive, 3 refs). */
  private static Bind sel3Bind() {
    Ident self = gid("M31P", "sel3");
    Ident a = lid("p2sa");
    Ident b = lid("p2sb");
    Ident c = lid("p2sc");
    return fun(self,
        List.of(localBinder(a, LIFTED), localBinder(b, LIFTED), localBinder(c, LIFTED)),
        LIFTED, new App(c, List.of()));
  }

  /** {@code goS f x y}: recurse down {@code x}, select via {@code sel3} at Nil. */
  private static Bind goSBind(Ctors3 ct) {
    Ident self = gid("M31P", "goS");
    Ident sel = gid("M31P", "sel3");
    Ident f = lid("p2sf");
    Ident x = lid("p2sx");
    Ident y = lid("p2sy");
    Ident b = lid("p2sb2");
    Ident h = lid("p2sh");
    Ident t = lid("p2st");
    Expr body = new CaseE(new App(x, List.of()), localBinder(b, LIFTED), alg(),
        List.of(
            new Alt("data", ct.nil(), null, List.of(),
                new App(sel, List.of(new VarArg(f), new VarArg(x), new VarArg(y)))),
            new Alt("data", ct.cons(), null,
                List.of(localBinder(h, INT), localBinder(t, LIFTED)),
                new App(self, List.of(new VarArg(f), new VarArg(t), new VarArg(y))))));
    return fun(self,
        List.of(localBinder(f, LIFTED), localBinder(x, LIFTED), localBinder(y, LIFTED)),
        LIFTED, body);
  }

  /** {@code mh w r x = x +# w} (non-recursive, mixed 2-word/1-ref formals). */
  private static Bind mhBind() {
    Ident self = gid("M31P", "mh");
    Ident w = lid("p2mw");
    Ident r = lid("p2mr");
    Ident x = lid("p2mx");
    Ident res = lid("p2mres");
    Expr body = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(w)), INT, null),
        localBinder(res, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), new App(res, List.of()))));
    return fun(self,
        List.of(localBinder(w, INT), localBinder(r, LIFTED), localBinder(x, INT)), INT, body);
  }

  /** {@code goM box n acc}: per-step {@code mh 5 box k} call admits {@code mh}. */
  private static Bind goMBind() {
    Ident self = gid("M31P", "goM");
    Ident mh = gid("M31P", "mh");
    Ident box = lid("p2mb");
    Ident n = lid("p2mn");
    Ident acc = lid("p2macc");
    Ident c = lid("p2mc");
    Ident n1 = lid("p2mn1");
    Ident t = lid("p2mt");
    Ident a1 = lid("p2ma1");
    Expr rec = new App(self, List.of(new VarArg(box), new VarArg(n1), new VarArg(a1)));
    Expr accStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(t)), INT, null),
        localBinder(a1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr tStep = new CaseE(
        new App(mh, List.of(new LitArg(intLit("5")), new VarArg(box), new VarArg(n))),
        localBinder(t, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), accStep)));
    Expr nStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), tStep)));
    Expr body = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), nStep)));
    return fun(self,
        List.of(localBinder(box, LIFTED), localBinder(n, INT), localBinder(acc, INT)), INT, body);
  }

  private static long f3Oracle(long a, long b, long x) {
    return (x + a) * 33 + b;
  }

  private static long goFOracle(long n) {
    long acc = 0;
    for (long k = 1; k <= n; k++) {
      acc += f3Oracle(7, 11, k);
    }
    return acc;
  }

  private static long goMOracle(long n) {
    long acc = 0;
    for (long k = 1; k <= n; k++) {
      acc += k + 5;
    }
    return acc;
  }

  private static void pillar3TwoCapture() throws Exception {
    Ctors3 ct = ctors3();
    List<Bind> binds = new ArrayList<>();
    binds.add(f3Bind());
    binds.add(goFBind());
    binds.add(applyPAPBind());
    binds.add(goOpaqueBind());
    binds.add(sel3Bind());
    binds.add(goSBind(ct));
    binds.add(mhBind());
    binds.add(goMBind());
    Compiled cP = compileDoc(docOf("M31P", binds, ct.table()));
    checkLoader(cP, "w28f 2-capture Pap module");

    // --- W2: f a b applied to x (the higher-order-pap opaque-pap shape).
    Info fInfo = linkEntry(cP, "M31P", "f", 3,
        List.of("int", "int", "int"), List.of("int"));
    Pap papF1 = new Pap.W2(fInfo, 7L, 11L, 1);
    Pap papF2 = new Pap.W2(fInfo, 1L, 2L, 1);
    Object hF1 = JvmDirectSupport.resolveHo(papF1, 1, 0, true);
    Object hF2 = JvmDirectSupport.resolveHo(papF2, 1, 0, true);
    check(hF1 != null && hF2 != null, "w28f: 2-capture Pap.W2 (f a b) resolves");
    check(hF1 != hF2, "w28f: distinct 2-capture Paps bind fresh targets");
    if (hF1 != null && hF2 != null) {
      Fiber fh = new Fiber(1 << 20, 1 << 20, false);
      check(JvmDirectSupport.hoCallW(hF1, fh, 100, JvmDirectSupport.maxDepth()) == f3Oracle(7, 11, 100),
          "w28f: (f 7 11) 100 exact via $jvmDirect");
      check(JvmDirectSupport.hoCallW(hF2, fh, 100, JvmDirectSupport.maxDepth()) == f3Oracle(1, 2, 100),
          "w28f: (f 1 2) 100 exact via $jvmDirect");
      check(!fh.jvmDirectAbort,
          "w28f: 2-capture HO calls commit with 0 fallback frames");
    }
    // End-to-end through the NOINLINE boundary: opaque kernel exact.
    for (long n : new long[] {0, 7, 500}) {
      Fiber g = runEntry(cP, "M31P", "goOpaque", 3, List.of("lifted", "int", "int"),
          List.of("int"), new long[] {n, 0}, new Object[] {papF1}, 1 << 20, 1 << 20);
      check(g.w[0] == goFOracle(n),
          "w28f: opaque-pap kernel via applyPAP exact (n=" + n + " got=" + g.w[0] + ")");
      Fiber d = runEntry(cP, "M31P", "goF", 2, List.of("int", "int"),
          List.of("int"), new long[] {n, 0}, new Object[0], 1 << 20, 1 << 20);
      check(d.w[0] == goFOracle(n),
          "w28f: direct fusion kernel exact (n=" + n + " got=" + d.w[0] + ")");
    }

    // --- R2: two captured references over a 3-formal callee.
    Info sel3Info = linkEntry(cP, "M31P", "sel3", 3,
        List.of("lifted", "lifted", "lifted"), List.of("lifted"));
    Object cellB1 = consV(301, nilV());
    Object cellB2 = consV(302, nilV());
    Object yVal = consV(303, nilV());
    Pap papR2 = new Pap.R2(sel3Info, cellB1, cellB2, 1);
    Object hR2 = JvmDirectSupport.resolveHo(papR2, 0, 1, false);
    check(hR2 != null, "w28f: 2-capture Pap.R2 resolves");
    if (hR2 != null) {
      Fiber fr = new Fiber(1 << 20, 1 << 20, false);
      check(JvmDirectSupport.hoCallR(hR2, fr, yVal, JvmDirectSupport.maxDepth()) == yVal,
          "w28f: 2-capture ref Pap applies exactly");
      check(!fr.jvmDirectAbort, "w28f: 2-capture ref call commits with 0 fallback frames");
    }
    Object yBox = nilV();
    Fiber gs = runEntry(cP, "M31P", "goS", 3,
        List.of("lifted", "lifted", "lifted"), List.of("lifted"),
        new long[0], new Object[] {nilV(), listV(1, 3), yBox}, 1 << 20, 1 << 20);
    check(gs.r[0] == yBox, "w28f: 3-formal ref worker selects exactly via $jvmDirect");

    // --- W1R1: mixed word/ref captures over a mixed-formal callee.
    Info mhInfo = linkEntry(cP, "M31P", "mh", 3,
        List.of("int", "lifted", "int"), List.of("int"));
    Pap papM = new Pap.W1R1(mhInfo, 5L, nilV(), new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    Object hM = JvmDirectSupport.resolveHo(papM, 1, 0, true);
    check(hM != null, "w28f: mixed Pap.W1R1 resolves");
    if (hM != null) {
      Fiber fm = new Fiber(1 << 20, 1 << 20, false);
      check(JvmDirectSupport.hoCallW(hM, fm, 41, JvmDirectSupport.maxDepth()) == 46,
          "w28f: mixed-capture Pap applies exactly");
      check(!fm.jvmDirectAbort, "w28f: mixed-capture call commits with 0 fallback frames");
    }
    Fiber gm = runEntry(cP, "M31P", "goM", 3, List.of("lifted", "int", "int"),
        List.of("int"), new long[] {50, 0}, new Object[] {nilV()}, 1 << 20, 1 << 20);
    check(gm.w[0] == goMOracle(50),
        "w28f: mixed-formal driver exact (got=" + gm.w[0] + ")");
  }
}
