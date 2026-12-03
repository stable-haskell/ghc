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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.MethodModel;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 watchdog follow-up (job-1127, {@code overflow2}):
 * {@code GHC.Internal.Bignum.Integer: plan-target record has no verdict
 * for integerRem$arm0_1}. A mega-case parent (here {@code dispatch},
 * standing in for {@code integerRem}) has a heavy arm lifted by
 * {@link ColdArmOutlining} into a synthesized {@code <fun>$arm<case>_<arm>}
 * helper. The helper is admitted for emission and gets an entry label,
 * but it is NOT an entry-document binder, so resolving it against the
 * entry document's verdict map threw {@link Json.Refused} and broke
 * every {@code --record-targets} build of the module.
 *
 * <p>Legs (See Note [Plan-target record excludes synthesized helpers]
 * in Codegen): the regression leg drives the REAL production path
 * ({@link Main#compileModule} with a live target-rows map, which runs
 * the exact rows loop that refused) on a 10-heavy-arm prim case plus a
 * 10-heavy-arm alg case; the positive legs validate the recorded rows
 * against the PlanTargetRecordCheck contract and execute the dispatch
 * exactly; the negative legs prove a missing genuine top-level verdict
 * still refuses fail-closed through the production helper
 * ({@link Main#recordTargetVerdict}) and that the filter drops nothing
 * genuine.
 *
 * <p>Run with the built compiler/RTS/BC classpath:
 * {@code java -Xverify:all -cp RTS:COMPILER:COMPILER_TEST
 * ghcjvm.compiler.PlanTargetSyntheticHelperCheck}.
 */
public final class PlanTargetSyntheticHelperCheck {
  private PlanTargetSyntheticHelperCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    if (!ok) {
      FAILURES.add(name);
      System.out.println("FAIL " + name);
    } else {
      checks++;
    }
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      FAILURES.add(name + " :: " + detail);
      System.out.println("FAIL " + name + " :: " + detail);
    } else {
      checks++;
    }
  }

  // ------------------------------------------------------------ JSTG builders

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

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", "M", "d", name, null, -1);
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

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Heavy chain arm: 20 nested {@code +#} prim cases over {@code base}
   * plus an arm-specific tail. Each arm is ~120 AST nodes, well above
   * the outlining weight budget, so every arm of a qualifying case is
   * lifted into a {@code <fun>$arm<case>_<arm>} helper.
   */
  private static Expr heavyChain(Ident base, int k, long[] consts) {
    Ident t20 = lid("t20_" + k);
    Expr e = new OpE(primop("+#"),
        List.of(new VarArg(t20), new LitArg(intLit(String.valueOf(k)))), INT, null);
    for (int i = 20; i >= 1; i--) {
      Ident prev = i == 1 ? base : lid("t" + (i - 1) + "_" + k);
      Ident cur = lid("t" + i + "_" + k);
      e = new CaseE(
          new OpE(primop("+#"),
              List.of(new VarArg(prev), new LitArg(intLit(String.valueOf(consts[i - 1])))),
              INT, null),
          localBinder(cur, INT),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), e)));
    }
    return e;
  }

  private static long[] armConsts(int k) {
    long[] consts = new long[20];
    for (int i = 0; i < 20; i++) {
      consts[i] = 100L * (k + 1) + i;
    }
    return consts;
  }

  private static long armConstSum(int k) {
    long sum = 0;
    for (long c : armConsts(k)) {
      sum += c;
    }
    return sum;
  }

  private static Bind spinBind() {
    Ident spin = gid("spin");
    Ident x = lid("x");
    CaseE loop = new CaseE(new App(x, List.of()), localBinder(lid("xs"), INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(spin, List.of(new VarArg(x))))));
    return fun(spin, List.of(localBinder(x, INT)), INT, loop);
  }

  /** Mega literal case: 10 heavy arms over {@code Int#} plus a tiny default. */
  private static Doc megaPrimDoc() {
    Ident s = lid("s");
    List<Alt> alts = new ArrayList<>();
    for (int k = 0; k < 10; k++) {
      alts.add(new Alt("lit", null, intLit(String.valueOf(k)), List.of(),
          heavyChain(s, k, armConsts(k))));
    }
    alts.add(new Alt("default", null, null, List.of(), new App(s, List.of())));
    CaseE dispatch = new CaseE(new App(s, List.of()), localBinder(lid("ds"), INT),
        new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
    return docOf("M", List.of(spinBind(),
        fun(gid("dispatch"), List.of(localBinder(s, INT)), INT, dispatch)), false, Map.of());
  }

  private static long expectedPrim(int k, long input) {
    if (k < 0 || k > 9) {
      return input;
    }
    return input + armConstSum(k) + k;
  }

  /** Mega ADT case: 10 single-field constructors with heavy arms. */
  private static Doc megaAlgDoc() {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    List<Ident> kids = new ArrayList<>();
    for (int k = 0; k < 10; k++) {
      Ident kid = conIdent("K" + k);
      kids.add(kid);
      ctors.put(kid.key(), new Constructor(kid, null, k, 1, List.of(Rep.INT), null));
    }
    Ident t = lid("t");
    List<Alt> alts = new ArrayList<>();
    for (int k = 0; k < 10; k++) {
      Ident f = lid("f_" + k);
      alts.add(new Alt("data", kids.get(k), null, List.of(localBinder(f, INT)),
          heavyChain(f, 100 + k, armConsts(k))));
    }
    alts.add(new Alt("default", null, null, List.of(), new LitE(intLit("0"))));
    CaseE dispatch = new CaseE(new App(t, List.of()), localBinder(lid("dt"), LIFTED),
        new AltType("alg", 0, null, null), List.copyOf(alts));
    return docOf("M", List.of(
        fun(gid("dispatch"), List.of(localBinder(t, LIFTED)), INT, dispatch)), false, ctors);
  }

  private static long expectedAlg(int k, long field) {
    return field + armConstSum(k) + 100 + k;
  }

  // ------------------------------------------------------------ record driver

  private record Recorded(
      Map<String, Admission.Verdict> verdicts, byte[] classBytes, String className,
      String manifest, List<Map<String, Object>> rows) {}

  /** The exact production path: admit + emit the module with a live rows map. */
  private static Recorded recordModule(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, List<Map<String, Object>>> targetRows = new LinkedHashMap<>();
    Map<String, byte[]> entries =
        Main.compileModule(admission, doc, null, null, null, targetRows);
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
    String className = null;
    String manifest = null;
    byte[] classBytes = null;
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        className = e.getKey().substring(0, e.getKey().length() - ".class".length());
        classBytes = e.getValue();
      } else if (e.getKey().endsWith(".link.json")) {
        manifest = new String(e.getValue(), StandardCharsets.UTF_8);
      }
    }
    if (className == null || manifest == null) {
      throw new IllegalStateException("no class/manifest entries: " + entries.keySet());
    }
    List<Map<String, Object>> rows = targetRows.get(doc.module());
    if (rows == null) {
      throw new IllegalStateException("no target rows for " + doc.module());
    }
    return new Recorded(verdicts, classBytes, className, manifest, rows);
  }

  private static Map<String, Object> object(Object value) throws Json.Refused {
    return Json.obj(value, "target-record check object");
  }

  private static List<Object> array(Object value) throws Json.Refused {
    return Json.arr(value, "target-record check array");
  }

  private static String string(Object value) throws Json.Refused {
    return Json.str(value, "target-record check string");
  }

  /** Row validation mirroring the PlanTargetRecordCheck contract. */
  private static void validateRows(String tag, Recorded r, Doc doc, Set<String> rowNames)
      throws Exception {
    Set<String> original = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          original.add(b.binder().id().key());
        }
      }
    }
    Set<String> seenNames = new HashSet<>();
    Set<String> seenMethods = new HashSet<>();
    ClassModel model = ClassFile.of().parse(r.classBytes());
    Map<String, Object> manifest = object(Json.parse(r.manifest().getBytes(StandardCharsets.UTF_8), 128));
    List<Object> bindings = array(manifest.get("bindings"));
    for (Map<String, Object> row : r.rows()) {
      check(tag + ".row.keys", row.keySet().equals(Set.of(
          "worker", "owner", "method", "class", "bank_x", "bank_y")), row.keySet().toString());
      Map<String, Object> worker = object(row.get("worker"));
      Set<String> keys = new HashSet<>(Set.of("entity", "unit", "module", "name", "ns"));
      if (worker.containsKey("ord")) {
        keys.add("ord");
      }
      if (worker.containsKey("parent")) {
        keys.add("parent");
      }
      check(tag + ".worker.keys", worker.keySet().equals(keys), worker.keySet().toString());
      String id = Json.render(worker);
      // The core Pin: every recorded row is an original top-level binder
      // identity. A synthesized helper recorded here would be a ghost.
      check(tag + ".worker.original", original.contains(id), id);
      String owner = string(row.get("owner"));
      String method = string(row.get("method"));
      String classEntry = string(row.get("class"));
      check(tag + ".owner", owner.equals(r.className()), owner);
      check(tag + ".class", classEntry.equals(r.className() + ".class"), classEntry);
      check(tag + ".method.shape", method.matches("b(?:0|[1-9][0-9]*)"), method);
      check(tag + ".banks",
          Integer.valueOf(0).equals(row.get("bank_x"))
              && Integer.valueOf(1).equals(row.get("bank_y")),
          row.toString());
      check(tag + ".method.unique", seenMethods.add(owner + "#" + method), method);
      final String want = method;
      check(tag + ".method.emitted", model.methods().stream().anyMatch(m ->
          m.methodName().stringValue().equals(want)
              && m.methodType().stringValue().equals("(Lghcjvm/rts/Fiber;)I")), method);
      int hits = 0;
      for (Object value : bindings) {
        Map<String, Object> b = object(value);
        if (id.equals(Json.render(b.get("id")))) {
          check(tag + ".link.admitted",
              Set.of("function", "caf").contains(b.get("kind")) && !b.containsKey("refusal"),
              b.toString());
          check(tag + ".link.label", ("b" + b.get("label")).equals(method), b.toString());
          hits++;
        }
      }
      check(tag + ".link.once", hits == 1, id + " hits=" + hits);
      seenNames.add(string(worker.get("name")));
    }
    check(tag + ".row.names", seenNames.equals(rowNames), seenNames.toString());
  }

  // ------------------------------------------------------------ execution smoke

  private static Info linkEntry(Recorded r, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(r.className() + ".class", r.classBytes());
    files.put(r.className() + ".link.json",
        r.manifest().getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link("M", entry, arity, argReps, resultReps);
  }

  private static long runPrimDispatch(Recorded r, long input) throws Exception {
    Info info = linkEntry(r, "dispatch", 1, List.of("int"), List.of("int"));
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = input;
    f.next = info;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      if (++yields > 1000) {
        throw new IllegalStateException("no DONE for input " + input);
      }
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static long runAlgDispatch(Recorded r, int tag, long field) throws Exception {
    Info info = linkEntry(r, "dispatch", 1, List.of("lifted"), List.of("int"));
    Info ctor = Info.constructor("K" + tag, tag,
        new byte[] {Abi.REP_INT}, new String[] {"int"});
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = new Con.W1(ctor, field);
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  // ------------------------------------------------------------ legs

  /** Regression: the watchdog shape records cleanly through production code. */
  private static void regressionLeg() throws Exception {
    // Prim mega-case: 10 heavy arms, the integerRem$arm0_1 shape. Pre-fix,
    // recordModule threw `M: plan-target record has no verdict for
    // dispatch$arm0_...` from the exact rows loop that refused job-1127.
    Recorded prim = recordModule(megaPrimDoc());
    check("regression.prim.outlining.fired", prim.manifest().contains("$arm"));
    check("regression.prim.rows.noSynthetic",
        prim.rows().stream().noneMatch(row -> {
          try {
            return string(object(row.get("worker")).get("name")).contains("$arm");
          } catch (Json.Refused r) {
            return true;
          }
        }),
        prim.rows().toString());
    Loader.check(prim.className(), prim.className(), prim.classBytes());
    check("regression.prim.loader", true);
    validateRows("regression.prim", prim, megaPrimDoc(), Set.of("dispatch", "spin"));

    Recorded alg = recordModule(megaAlgDoc());
    check("regression.alg.outlining.fired", alg.manifest().contains("$arm"));
    Loader.check(alg.className(), alg.className(), alg.classBytes());
    check("regression.alg.loader", true);
    validateRows("regression.alg", alg, megaAlgDoc(), Set.of("dispatch"));

    // The manifest covers every emitted worker (helpers included) while
    // the rows cover exactly the binder-backed plan targets.
    check("regression.prim.recordIsBinderSubset",
        prim.rows().size() < array(object(Json.parse(
            prim.manifest().getBytes(StandardCharsets.UTF_8), 128)).get("bindings")).size(),
        "rows=" + prim.rows().size());
  }

  /** Positive: general rows, boundary defaults, and exact execution. */
  private static void positiveLeg() throws Exception {
    Recorded prim = recordModule(megaPrimDoc());
    // Boundary: a mid arm and the tiny default arm both answer exactly,
    // so outlining preserved semantics on the recorded entry.
    check("positive.prim.arm2", runPrimDispatch(prim, 2) == expectedPrim(2, 2));
    check("positive.prim.default", runPrimDispatch(prim, 99) == expectedPrim(99, 99));
    Recorded alg = recordModule(megaAlgDoc());
    check("positive.alg.arm3", runAlgDispatch(alg, 3, 1000) == expectedAlg(3, 1000));

    // Precision: the filter drops nothing genuine. Every admitted
    // top-level closure key of the entry document keeps its label.
    for (Map.Entry<Doc, Set<String>> e : Map.of(
        megaPrimDoc(), Set.of(gid("dispatch").key(), gid("spin").key()),
        megaAlgDoc(), Set.of(gid("dispatch").key())).entrySet()) {
      Admission admission = new Admission(Map.of(e.getKey().module(), e.getKey()));
      Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
      for (Item item : e.getKey().bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            Admission.Verdict v = admission.admitBind(e.getKey(), b);
            verdicts.put(v.id().key(), v);
          }
        }
      }
      Codegen cg = new Codegen(admission, e.getKey(), verdicts);
      cg.compile();
      check("positive.filter.precise.keys" + e.getValue().size(),
          cg.targetLabels().keySet().equals(e.getValue()),
          cg.targetLabels().keySet().toString());
    }
  }

  /** Negative: a missing genuine verdict still refuses fail-closed. */
  private static void negativeLeg() throws Exception {
    Recorded prim = recordModule(megaPrimDoc());
    String genuine = gid("dispatch").key();
    check("negative.genuine.keyPresent", prim.verdicts().containsKey(genuine));
    // Production helper, present verdict: passes through.
    Admission.Verdict v = Main.recordTargetVerdict(prim.verdicts(), "M", genuine);
    check("negative.present.returnsVerdict", v.id().key().equals(genuine));
    // Production helper, missing genuine verdict: refuses fail-closed with
    // the exact watchdog message shape.
    Map<String, Admission.Verdict> tampered = new LinkedHashMap<>(prim.verdicts());
    tampered.remove(genuine);
    boolean refused = false;
    String message = "";
    try {
      Main.recordTargetVerdict(tampered, "M", genuine);
    } catch (Json.Refused r) {
      refused = true;
      message = r.getMessage();
    }
    check("negative.missing.refuses", refused);
    check("negative.missing.message",
        message.contains("plan-target record has no verdict for "),
        message);
  }

  // ------------------------------------------------------------ driver

  private static int run() {
    try {
      regressionLeg();
    } catch (Exception e) {
      FAILURES.add("regression threw: " + e);
      e.printStackTrace(System.out);
    }
    try {
      positiveLeg();
    } catch (Exception e) {
      FAILURES.add("positive threw: " + e);
      e.printStackTrace(System.out);
    }
    try {
      negativeLeg();
    } catch (Exception e) {
      FAILURES.add("negative threw: " + e);
      e.printStackTrace(System.out);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    // Fail fast on any verification gap: the record rows name real
    // (Lghcjvm/rts/Fiber;)I methods, so the class must verify.
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println(
        "PlanTargetSyntheticHelperCheck: " + checks + " checks passed");
  }
}
