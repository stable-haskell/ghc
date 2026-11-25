// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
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
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 41-02 ({@code iso-w41-02}) codegen gate check: {@code
 * -Dghcjvm.codegen.unboxedPrimThunk=true} emits {@code Thunk.PrimResult}
 * thunks for statically scalar-returning bodies, with an {@code
 * Info.withPrimResult} descriptor lane. Covers the INV-QUAL-007 triad:
 * regression (default-off output is unchanged standard thunks, and
 * flag-on evaluation matches flag-off bit-for-bit at the Haskell value
 * level), positive (scalar bodies on every supported capture shape box
 * through the lane and evaluate exactly), and negative (non-scalar,
 * polymorphic, and multi-field bodies are never mis-tagged).
 *
 * <p>See Note [Unboxed PrimResult Thunk Gate] in {@link Codegen}.
 */
public final class Wave41UnboxedPrimThunkCheck {
  private Wave41UnboxedPrimThunkCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      gateDefaultsOff();
      analysisDirectScalar();
      analysisPassthroughs();
      analysisRefusals();
      laneMapping();
      allocShapes();
      positiveScalarFixtures();
      negativeFixtures();
      regressionFlagOff();
    } catch (Exception e) {
      FAILURES.add("unexpected exception: " + e);
    }
    if (FAILURES.isEmpty()) {
      System.out.println(
          "WAVE41-UNBOXED-PRIM-THUNK-CHECK: PASS (" + checks + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.out.println("WAVE41-UNBOXED-PRIM-THUNK-CHECK: FAILURES=" + FAILURES.size());
      for (String f : FAILURES) {
        System.out.println("FAIL " + f);
      }
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    } else {
      System.out.println("ok " + name);
    }
  }

  // ------------------------------------------------------------ gate leg

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withFlag(String value, ThrowingRunnable body) throws Exception {
    String key = Codegen.UNBOXED_PRIM_THUNK_PROPERTY;
    String prev = System.getProperty(key);
    try {
      if (value == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, value);
      }
      body.run();
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
  }

  // regression: the gate defaults to off, so stock compilation is unchanged.
  private static void gateDefaultsOff() throws Exception {
    withFlag(null, () -> {
      check("prim.regression.gate-default-off", !Codegen.unboxedPrimThunk(),
          "gate unexpectedly on");
    });
    withFlag("true", () -> {
      check("prim.regression.gate-on", Codegen.unboxedPrimThunk(), "gate did not engage");
    });
    withFlag("false", () -> {
      check("prim.regression.gate-explicit-off", !Codegen.unboxedPrimThunk(),
          "explicit false engaged the gate");
    });
  }

  // ------------------------------------------------------------ analysis legs

  private static Ident conId(String module, String name) {
    String key = "main:" + module + "." + name;
    return new Ident(key, "d", "main", module, "d", name, null, 0);
  }

  private static Ident varId(String name) {
    return new Ident("v-" + name, "v", null, null, "v", name, null, 0);
  }

  private static Constructor scalarDesc(String module, String name, List<Rep> fields) {
    Ident id = conId(module, name);
    Ident tycon = new Ident("t-" + module + "." + name, "t", "main", module, "t",
        name + "Type", null, 0);
    return new Constructor(id, tycon, 1, fields.size(), fields, null);
  }

  private static Map<String, Constructor> ctorMap(Constructor... descs) {
    Map<String, Constructor> out = new LinkedHashMap<>();
    for (Constructor d : descs) {
      out.put(d.id().key(), d);
    }
    return out;
  }

  // (+) positive: a direct single-word ConE is the scalar result.
  private static void analysisDirectScalar() {
    Constructor iHash = scalarDesc("GHC.Internal.Types", "I#", List.of(Rep.INT));
    Expr body = new ConE(iHash.id(), List.of(new VarArg(varId("w"))),
        List.of(List.of(Rep.INT)));
    check("prim.positive.direct-cone",
        Codegen.scalarResultCon(body, ctorMap(iHash)) == iHash, "direct I# refused");
  }

  // (+) positive: tick/let/uniform-case wrappers preserve the scalar result.
  private static void analysisPassthroughs() {
    Constructor iHash = scalarDesc("GHC.Internal.Types", "I#", List.of(Rep.INT));
    Ident w = varId("w");
    Expr cone = new ConE(iHash.id(), List.of(new VarArg(w)), List.of(List.of(Rep.INT)));
    check("prim.positive.tick",
        Codegen.scalarResultCon(new TickE("t", cone), ctorMap(iHash)) == iHash,
        "tick wrapper refused");
    check("prim.positive.let-body",
        Codegen.scalarResultCon(new LetE(false, false, List.of(), cone), ctorMap(iHash))
            == iHash,
        "let body refused");
    check("prim.positive.rec-let-body",
        Codegen.scalarResultCon(new LetE(false, true, List.of(), cone), ctorMap(iHash))
            == iHash,
        "rec let body refused");
    Ident r = varId("r");
    Binder binder = new Binder(varId("u"), List.of(Rep.LIFTED), false);
    AltType poly = new AltType("poly", 0, iHash.tycon(), Rep.LIFTED);
    Expr caseSame = new CaseE(new App(r, List.of()), binder, poly, List.of(
        new Alt("default", null, null, List.of(), cone),
        new Alt("default", null, null, List.of(), new TickE("t", cone))));
    check("prim.positive.uniform-case",
        Codegen.scalarResultCon(caseSame, ctorMap(iHash)) == iHash,
        "uniform case refused");
  }

  // (-) negative: every non-scalar shape is refused (fail-closed).
  private static void analysisRefusals() {
    Constructor iHash = scalarDesc("GHC.Internal.Types", "I#", List.of(Rep.INT));
    Constructor boxWR =
        scalarDesc("M", "BoxWR", List.of(Rep.INT, Rep.LIFTED));
    Constructor unit = scalarDesc("M", "Unit", List.of());
    Constructor box1 = scalarDesc("M", "Box1", List.of(Rep.LIFTED));
    Constructor boxed = scalarDesc("M", "BoxW", List.of(Rep.INT));
    Map<String, Constructor> ctors = ctorMap(iHash, boxWR, unit, box1, boxed);
    Ident w = varId("w");
    java.util.function.Function<Constructor, Expr> cone =
        d -> new ConE(d.id(), List.of(new VarArg(w)), List.of(List.of(Rep.INT)));
    check("prim.negative.multi-field",
        Codegen.scalarResultCon(
            new ConE(boxWR.id(), List.of(new VarArg(w), new VarArg(varId("r"))),
                List.of(List.of(Rep.INT), List.of(Rep.LIFTED))),
            ctors)
            == null,
        "multi-field accepted");
    check("prim.negative.nullary",
        Codegen.scalarResultCon(new ConE(unit.id(), List.of(), List.of()), ctors) == null,
        "nullary accepted");
    check("prim.negative.ref-field",
        Codegen.scalarResultCon(
            new ConE(box1.id(), List.of(new VarArg(varId("r"))),
                List.of(List.of(Rep.LIFTED))),
            ctors)
            == null,
        "ref field accepted");
    check("prim.negative.app",
        Codegen.scalarResultCon(new App(varId("o"), List.of()), ctors) == null,
        "variable application accepted");
    check("prim.negative.lit",
        Codegen.scalarResultCon(
            new LitE(new Lit("number", "int", "7", null, null, null, null, null)),
            ctors)
            == null,
        "literal accepted");
    check("prim.negative.op",
        Codegen.scalarResultCon(
            new OpE(new Op("primop", "addInt", null, null, null, null, null),
                List.of(new VarArg(w), new VarArg(w)), List.of(Rep.INT), null),
            ctors)
            == null,
        "primop accepted");
    check("prim.negative.unknown-con",
        Codegen.scalarResultCon(cone.apply(scalarDesc("M", "Ghost", List.of(Rep.INT))),
            ctors)
            == null,
        "unknown constructor accepted");
    Constructor tuple = new Constructor(conId("M", "Tup"), conId("M", "TupT"), 1, 1,
        List.of(Rep.INT), "tuple");
    Map<String, Constructor> withTuple = new LinkedHashMap<>(ctors);
    withTuple.put(tuple.id().key(), tuple);
    check("prim.negative.unboxed-tuple",
        Codegen.scalarResultCon(new ConE(tuple.id(), List.of(new VarArg(w)),
            List.of(List.of(Rep.INT))), withTuple)
            == null,
        "unboxed tuple accepted");
    Binder binder = new Binder(varId("u"), List.of(Rep.LIFTED), false);
    AltType poly = new AltType("poly", 0, unit.tycon(), Rep.LIFTED);
    Expr mixed = new CaseE(new App(varId("r"), List.of()), binder, poly, List.of(
        new Alt("default", null, null, List.of(), cone.apply(iHash)),
        new Alt("default", null, null, List.of(),
            new ConE(boxed.id(), List.of(new VarArg(w)), List.of(List.of(Rep.INT))))));
    check("prim.negative.mixed-case",
        Codegen.scalarResultCon(mixed, ctorMap(iHash, boxed)) == null,
        "mixed-constructor case accepted");
    Expr badAlt = new CaseE(new App(varId("r"), List.of()), binder, poly, List.of(
        new Alt("default", null, null, List.of(), cone.apply(iHash)),
        new Alt("default", null, null, List.of(), new App(varId("o"), List.of()))));
    check("prim.negative.case-with-poly-alt",
        Codegen.scalarResultCon(badAlt, ctors) == null, "case with poly alt accepted");
    Expr empty = new CaseE(new App(varId("r"), List.of()), binder, poly, List.of());
    check("prim.negative.empty-case",
        Codegen.scalarResultCon(empty, ctors) == null, "empty case accepted");
    Expr voidField = new ConE(boxed.id(), List.of(new VarArg(w)),
        List.of(List.of(Rep.VOID)));
    Constructor voidDesc = scalarDesc("M", "VoidBox", List.of(Rep.VOID));
    Map<String, Constructor> withVoid = new LinkedHashMap<>(ctors);
    withVoid.put(voidDesc.id().key(), voidDesc);
    check("prim.negative.void-field",
        Codegen.scalarResultCon(
            new ConE(voidDesc.id(), List.of(new VarArg(w)), List.of(List.of(Rep.VOID))),
            withVoid)
            == null,
        "void field accepted");
    check("prim.negative.void-marker-unused", voidField != null, "fixture");
  }

  // (+) positive boundary: the boxing-lane mapping names the documented lanes
  // and falls back to the direct lane for anything else.
  private static void laneMapping() {
    check("prim.positive.lane-int",
        Codegen.primBoxKindFor(scalarDesc("GHC.Internal.Types", "I#", List.of(Rep.INT)))
            == Info.BOX_INT_CACHE,
        "I# lane");
    check("prim.positive.lane-char",
        Codegen.primBoxKindFor(scalarDesc("GHC.Internal.Types", "C#", List.of(Rep.WORD)))
            == Info.BOX_CHAR_CACHE,
        "C# lane");
    check("prim.positive.lane-word",
        Codegen.primBoxKindFor(scalarDesc("GHC.Internal.Types", "W#", List.of(Rep.WORD)))
            == Info.BOX_WORD,
        "W# lane");
    check("prim.positive.lane-double",
        Codegen.primBoxKindFor(
            scalarDesc("GHC.Internal.Types", "D#", List.of(Rep.DOUBLE))) == Info.BOX_DOUBLE,
        "D# lane");
    check("prim.positive.lane-float",
        Codegen.primBoxKindFor(scalarDesc("GHC.Types", "F#", List.of(Rep.FLOAT)))
            == Info.BOX_FLOAT,
        "F# lane");
    check("prim.positive.lane-default",
        Codegen.primBoxKindFor(scalarDesc("M", "BoxW", List.of(Rep.INT)))
            == Info.BOX_CON_W1,
        "default lane");
    check("prim.positive.lane-unknown-module",
        Codegen.primBoxKindFor(scalarDesc("Other", "I#", List.of(Rep.INT)))
            == Info.BOX_CON_W1,
        "unknown-module I# should use the direct lane");
  }

  // (+) positive and (-) negative boundaries of the supported capture shapes.
  private static void allocShapes() {
    check("prim.positive.shape-00", Codegen.isPrimResultAllocShape(0, 0), "shape (0,0)");
    check("prim.positive.shape-10", Codegen.isPrimResultAllocShape(1, 0), "shape (1,0)");
    check("prim.positive.shape-01", Codegen.isPrimResultAllocShape(0, 1), "shape (0,1)");
    check("prim.positive.shape-11", Codegen.isPrimResultAllocShape(1, 1), "shape (1,1)");
    check("prim.negative.shape-02", !Codegen.isPrimResultAllocShape(0, 2), "shape (0,2)");
    check("prim.negative.shape-20", !Codegen.isPrimResultAllocShape(2, 0), "shape (2,0)");
    check("prim.negative.shape-03", !Codegen.isPrimResultAllocShape(0, 3), "shape (0,3)");
    check("prim.negative.shape-12", !Codegen.isPrimResultAllocShape(1, 2), "shape (1,2)");
    check("prim.negative.shape-21", !Codegen.isPrimResultAllocShape(2, 1), "shape (2,1)");
    check("prim.negative.shape-22", !Codegen.isPrimResultAllocShape(2, 2), "shape (2,2)");
  }

  // ------------------------------------------------------------ codegen harness

  private static Map<String, Object> lid(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> gid(String module, String entity, String ns,
      String name) {
    return Map.of("entity", entity, "unit", "main", "module", module, "ns", ns,
        "name", name);
  }

  private static Map<String, Object> var(String name) {
    return Map.of("var", lid(name));
  }

  private static Map<String, Object> litArgInt(String value) {
    return Map.of("lit", Map.of("l", "number", "type", "int", "value", value));
  }

  private static Map<String, Object> kone(String module, String name, List<?> args) {
    return Map.of("e", "con", "con", gid(module, "constructor", "d", name), "args", args,
        "arg_reps", List.of());
  }

  private static Map<String, Object> app(Object fun, List<?> args) {
    return Map.of("e", "app", "fun", fun, "args", args);
  }

  private static Map<String, Object> polyCase(Object scrut, String binder, Object rhs) {
    return Map.of("e", "case", "scrut", scrut,
        "binder", Map.of("id", lid(binder), "reps", List.of("lifted")),
        "alt_type", Map.of("t", "poly"), "alts",
        List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(), "rhs", rhs)));
  }

  private static Map<String, Object> formal(String name, List<String> reps) {
    return Map.of("id", lid(name), "reps", reps);
  }

  private static Map<String, Object> closure(String update, List<?> formals, Object body,
      List<String> results) {
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "closure");
    rhs.put("update", update);
    rhs.put("ccs", "dont-care");
    rhs.put("args", formals);
    rhs.put("free", List.of());
    rhs.put("body", body);
    rhs.put("type_reps", results);
    return rhs;
  }

  private static Map<String, Object> closureFree(String update, List<?> formals, Object body,
      List<String> results, List<String> free) {
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "closure");
    rhs.put("update", update);
    rhs.put("ccs", "dont-care");
    rhs.put("args", formals);
    rhs.put("free", free.stream().map(Wave41UnboxedPrimThunkCheck::lid).toList());
    rhs.put("body", body);
    rhs.put("type_reps", results);
    return rhs;
  }

  private static Map<String, Object> thunkBind(String name, Object body, List<String> free) {
    return Map.of("binder", Map.of("id", lid(name), "reps", List.of("lifted")),
        "rhs", closureFree("updatable", List.of(), body, List.of("lifted"), free));
  }

  private static Map<String, Object> letBind(String name, Object body, Object letBody,
      List<String> free, boolean rec) {
    return Map.of("e", "let", "rec", rec, "binds", List.of(thunkBind(name, body, free)),
        "body", letBody);
  }

  private static Map<String, Object> recLets(List<Map<String, Object>> binds, Object letBody) {
    return Map.of("e", "let", "rec", true, "binds", binds, "body", letBody);
  }

  private static Map<String, Object> topBind(String module, String name, List<?> formals,
      Object body, List<String> results) {
    return Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder",
            Map.of("id", gid(module, "binding", "v", name), "reps", List.of("lifted"),
                "exported", true),
            "rhs", closure("reentrant", formals, body, results))));
  }

  private static Map<String, Object> constructor(String module, String name,
      List<String> fields) {
    Map<String, Object> con = new LinkedHashMap<>();
    con.put("id", gid(module, "constructor", "d", name));
    con.put("tycon", gid(module, "tycon", "t", name + "Type"));
    con.put("tag", 1);
    con.put("rep_arity", fields.size());
    con.put("field_reps", fields);
    return con;
  }

  private static Map<String, Object> document(String module, List<Object> bindings,
      List<Object> constructors) {
    List<Object> tycons = new ArrayList<>();
    for (Object c : constructors) {
      @SuppressWarnings("unchecked")
      Map<String, Object> con = (Map<String, Object>) c;
      tycons.add(Map.of("id", con.get("tycon"), "constructors",
          List.of(Map.of("id", con.get("id"), "tag", 1))));
    }
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "prim-thunk-check")),
        Map.entry("profile",
            Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
                "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface",
            Map.of("hash", "cccccccccccccccccccccccccccccccc", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", constructors), Map.entry("tycons", tycons),
        Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, String module,
      Map<String, Object> doc) throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static byte[] classBytes(Map<String, byte[]> files, String module) {
    String prefix = "hs/main/" + module;
    byte[] bytes = files.get(prefix + ".class");
    if (bytes == null) {
      bytes = files.get(prefix);
    }
    if (bytes == null) {
      throw new IllegalStateException("no class bytes for " + module + ": " + files.keySet());
    }
    return bytes;
  }

  private static Map<String, byte[]> classesOnly(Map<String, byte[]> files) {
    Map<String, byte[]> out = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        out.put(e.getKey().substring(0, e.getKey().length() - ".class".length()),
            e.getValue());
      }
    }
    return out;
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(Wave41UnboxedPrimThunkCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void verifyClass(String tag, byte[] bytes) {
    ProbeLoader loader = new ProbeLoader();
    loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption
        .of(ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check(tag + ".verify", errors.isEmpty(), String.valueOf(errors));
  }

  private static List<Instruction> instructions(MethodModel method) {
    List<Instruction> out = new ArrayList<>();
    method.code().ifPresent(code -> code.elementStream()
        .filter(Instruction.class::isInstance).map(Instruction.class::cast)
        .forEach(out::add));
    return out;
  }

  private record PrimRefs(List<String> primFactories, boolean hasWithPrimResult,
      List<Object> initConsts) {}

  private static PrimRefs scanClass(byte[] bytes) {
    List<String> factories = new ArrayList<>();
    boolean lane = false;
    List<Object> consts = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      boolean isInit = m.methodName().equalsString("<init>");
      for (Instruction ins : instructions(m)) {
        if (ins instanceof InvokeInstruction ii) {
          String owner = ii.method().owner().asInternalName();
          String name = ii.method().name().stringValue();
          if ("ghcjvm/rts/Thunk$PrimResult".equals(owner)) {
            factories.add(name);
          }
          if ("ghcjvm/rts/Info".equals(owner) && "withPrimResult".equals(name)) {
            lane = true;
          }
        }
        if (isInit && ins instanceof ConstantInstruction ci) {
          consts.add(ci.constantValue());
        }
      }
    }
    return new PrimRefs(List.copyOf(factories), lane, List.copyOf(consts));
  }

  private static Object runEntry(Info entry, Object[] refs, long[] words) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE || f.faultMessage() != null) {
      throw new IllegalStateException(
          "entry failed status=" + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  // ------------------------------------------------------------ e2e legs

  private static final String SCALAR_MOD = "GHC.Internal.Types";

  private record Fixture(String module, List<Object> formals, List<String> argReps,
      Object body, List<Object> constructors, Object[] refs, long[] words, long want) {}

  private static Map<String, Object> scalarDoc(Fixture fx) {
    return document(fx.module(),
        List.of(topBind(fx.module(), "entry", fx.formals(), fx.body(), List.of("lifted"))),
        fx.constructors());
  }

  private static Info linkFixture(Map<String, byte[]> files, Fixture fx)
      throws Linker.Refused, Loader.Rejected, Json.Refused {
    return new Linker(files).link(fx.module(), "entry", fx.formals().size(), fx.argReps(),
        List.of("lifted"));
  }

  private record Compiled(Map<String, byte[]> files, byte[] bytes, PrimRefs refs) {}

  private static Compiled compileAndScan(String tag, Fixture fx) throws Exception {
    Path work = Files.createTempDirectory("prim-" + fx.module().toLowerCase() + "-");
    Map<String, byte[]> files = compile(work, fx.module(), scalarDoc(fx));
    byte[] bytes = classBytes(files, fx.module());
    verifyClass(tag, bytes);
    String internal = "hs/main/" + fx.module();
    new Loader(classesOnly(files)).verify(internal, internal);
    return new Compiled(files, bytes, scanClass(bytes));
  }

  // (+) positive: scalar thunks on every supported capture shape box through
  // the lane and evaluate to the exact expected value. Bare single-node
  // constructor bodies would go down the Tier-1 eager path (no thunk at
  // all), so the flat legs scrutinize an unevaluated reference first and
  // the empty-capture legs ride recursive groups (both stay lazy).
  private static void positiveScalarFixtures() throws Exception {
    withFlag("true", () -> {
      // (1,1): uniform-case body through the flat factory leg.
      Fixture w1r1 = new Fixture("PrimT10",
          List.of(formal("w", List.of("int")), formal("r", List.of("lifted")),
              formal("s", List.of())),
          List.of("int", "lifted"),
          letBind("t",
              polyCase(app(lid("r"), List.of()), "u",
                  kone(SCALAR_MOD, "I#", List.of(var("w")))),
              app(lid("t"), List.of()), List.of("r", "w"), false),
          List.of(constructor(SCALAR_MOD, "I#", List.of("int"))), new Object[] {new Object()},
          new long[] {41L}, 41L);
      Compiled c11 = compileAndScan("prim.positive.w1r1", w1r1);
      check("prim.positive.w1r1-factory",
          c11.refs().primFactories().equals(List.of("ofWord1Ref1")),
          String.valueOf(c11.refs().primFactories()));
      check("prim.positive.w1r1-lane", c11.refs().hasWithPrimResult(), "no withPrimResult");
      check("prim.positive.w1r1-lane-kind",
          c11.refs().initConsts().stream().anyMatch(c -> c.equals((int) Info.BOX_INT_CACHE)),
          String.valueOf(c11.refs().initConsts()));
      Object got11 = runEntry(linkFixture(c11.files(), w1r1), w1r1.refs(), w1r1.words());
      check("prim.positive.w1r1-eval", got11 instanceof Con.W1 w11 && w11.w0 == w1r1.want(),
          String.valueOf(got11));

      // (0,0): recursive-knot general leg (`new PrimResult(Info)`).
      Fixture e0 = new Fixture("PrimT00", List.of(formal("s", List.of())), List.of(),
          recLets(List.of(thunkBind("t", kone(SCALAR_MOD, "I#", List.of(litArgInt("7"))),
              List.of())), app(lid("t"), List.of())),
          List.of(constructor(SCALAR_MOD, "I#", List.of("int"))), new Object[0],
          new long[0], 7L);
      Compiled c00 = compileAndScan("prim.positive.e0", e0);
      check("prim.positive.e0-ctor", c00.refs().primFactories().equals(List.of("<init>")),
          String.valueOf(c00.refs().primFactories()));
      check("prim.positive.e0-lane", c00.refs().hasWithPrimResult(), "no withPrimResult");
      Object got0 = runEntry(linkFixture(c00.files(), e0), e0.refs(), e0.words());
      check("prim.positive.e0-eval", got0 instanceof Con.W1 w0 && w0.w0 == e0.want(),
          String.valueOf(got0));

      // (1,0): recursive-knot general leg (`new PrimResult(Info)` + setter).
      Fixture w1 = new Fixture("PrimT12", List.of(formal("w", List.of("int")),
          formal("s", List.of())), List.of("int"),
          recLets(List.of(thunkBind("t", kone(SCALAR_MOD, "I#", List.of(var("w"))),
              List.of("w"))), app(lid("t"), List.of())),
          List.of(constructor(SCALAR_MOD, "I#", List.of("int"))), new Object[0],
          new long[] {41L}, 41L);
      Compiled c10 = compileAndScan("prim.positive.w1", w1);
      check("prim.positive.w1-ctor", c10.refs().primFactories().equals(List.of("<init>")),
          String.valueOf(c10.refs().primFactories()));
      check("prim.positive.w1-lane", c10.refs().hasWithPrimResult(), "no withPrimResult");
      Object got = runEntry(linkFixture(c10.files(), w1), w1.refs(), w1.words());
      check("prim.positive.w1-eval", got instanceof Con.W1 w && w.w0 == w1.want(),
          String.valueOf(got));

      // (0,1): uniform-case body through the flat factory leg.
      Fixture r1 = new Fixture("PrimT01",
          List.of(formal("r", List.of("lifted")), formal("s", List.of())),
          List.of("lifted"),
          letBind("t",
              polyCase(app(lid("r"), List.of()), "u",
                  kone(SCALAR_MOD, "I#", List.of(litArgInt("7")))),
              app(lid("t"), List.of()), List.of("r"), false),
          List.of(constructor(SCALAR_MOD, "I#", List.of("int"))), new Object[] {new Object()},
          new long[0], 7L);
      Compiled c01 = compileAndScan("prim.positive.r1", r1);
      check("prim.positive.r1-factory", c01.refs().primFactories().equals(List.of("ofRef1")),
          String.valueOf(c01.refs().primFactories()));
      check("prim.positive.r1-lane", c01.refs().hasWithPrimResult(), "no withPrimResult");
      Object got01 = runEntry(linkFixture(c01.files(), r1), r1.refs(), r1.words());
      check("prim.positive.r1-eval", got01 instanceof Con.W1 w01 && w01.w0 == r1.want(),
          String.valueOf(got01));

      // (+) boundary: a non-canonical single-word constructor boxes through
      // the direct lane and still evaluates exactly.
      String customMod = "PrimTCW";
      Fixture cw = new Fixture(customMod,
          List.of(formal("w", List.of("int")), formal("r", List.of("lifted")),
              formal("s", List.of())),
          List.of("int", "lifted"),
          letBind("t",
              polyCase(app(lid("r"), List.of()), "u",
                  kone(customMod, "BoxW", List.of(var("w")))),
              app(lid("t"), List.of()), List.of("r", "w"), false),
          List.of(constructor(customMod, "BoxW", List.of("int"))), new Object[] {new Object()},
          new long[] {41L}, 41L);
      Compiled cCw = compileAndScan("prim.positive.custom", cw);
      check("prim.positive.custom-factory",
          cCw.refs().primFactories().equals(List.of("ofWord1Ref1")),
          String.valueOf(cCw.refs().primFactories()));
      check("prim.positive.custom-lane", cCw.refs().hasWithPrimResult(), "no withPrimResult");
      check("prim.positive.custom-lane-kind",
          cCw.refs().initConsts().stream().anyMatch(c -> c.equals((int) Info.BOX_CON_W1)),
          String.valueOf(cCw.refs().initConsts()));
      Object gotCw = runEntry(linkFixture(cCw.files(), cw), cw.refs(), cw.words());
      check("prim.positive.custom-eval", gotCw instanceof Con.W1 wCw && wCw.w0 == cw.want(),
          String.valueOf(gotCw));
    });

    // Note: the flat `of0` factory leg has no end-to-end fixture by design.
    // A non-recursive empty-capture scalar let never survives to allocation
    // as a thunk: Tier-1 optimistic evaluation, the $direct worker, and the
    // eager paths inline it first (observed while developing this check), so
    // only recursive groups still allocate empty-capture scalar thunks, and
    // those ride the general `new PrimResult(Info)` leg covered above. The
    // `of0` arm stays as the shape-symmetric factory for completeness, and
    // the (0,0) capture shape itself is pinned by `prim.positive.shape-00`.
  }

  private record NegFixture(String module, List<Object> formals, List<String> argReps,
      Object body, List<Object> constructors) {}

  private static void checkNegativeFixture(String tag, NegFixture fx, Object[] refs,
      long[] words, java.util.function.Predicate<Object> valid) throws Exception {
    Path work = Files.createTempDirectory("prim-neg-");
    Map<String, Object> doc = document(fx.module(),
        List.of(topBind(fx.module(), "entry", fx.formals(), fx.body(), List.of("lifted"))),
        fx.constructors());
    Map<String, byte[]> files = compile(work, fx.module(), doc);
    byte[] bytes = classBytes(files, fx.module());
    verifyClass(tag, bytes);
    String internal = "hs/main/" + fx.module();
    new Loader(classesOnly(files)).verify(internal, internal);
    PrimRefs scanned = scanClass(bytes);
    check(tag + ".no-prim-factory", scanned.primFactories().isEmpty(),
        String.valueOf(scanned.primFactories()));
    check(tag + ".no-prim-lane", !scanned.hasWithPrimResult(), "withPrimResult emitted");
    Info entry = new Linker(files).link(fx.module(), "entry", fx.formals().size(),
        fx.argReps(), List.of("lifted"));
    Object got = runEntry(entry, refs, words);
    check(tag + ".eval", valid.test(got), String.valueOf(got));
  }

  // (-) negative: non-scalar, polymorphic, and multi-field bodies are never
  // mis-tagged as PrimResult and still evaluate exactly.
  private static void negativeFixtures() throws Exception {
    withFlag("true", () -> {
      Object o1 = new Object();
      // Polymorphic body: a bare variable application stays a standard thunk.
      checkNegativeFixture("prim.negative.poly",
          new NegFixture("PrimTN", List.of(formal("o", List.of("lifted")), formal("s", List.of())),
              List.of("lifted"),
              recLets(
                  List.of(thunkBind("z", kone("PrimTN", "Unit", List.of()), List.of()),
                      thunkBind("t", app(lid("z"), List.of()), List.of("z"))),
                  app(lid("t"), List.of())),
              List.of(constructor("PrimTN", "Unit", List.of()))),
          new Object[] {o1}, new long[0], got -> got instanceof Con);
      // Multi-field body: two physical fields are not a scalar result.
      // Recursive so the standard thunk stays lazy (a bare ConE would go eager).
      checkNegativeFixture("prim.negative.multi",
          new NegFixture("PrimTM",
              List.of(formal("w", List.of("int")), formal("r", List.of("lifted")),
                  formal("s", List.of())),
              List.of("int", "lifted"),
              recLets(
                  List.of(thunkBind("t",
                      kone("PrimTM", "BoxWR", List.of(var("w"), var("r"))),
                      List.of("w", "r"))),
                  app(lid("t"), List.of())),
              List.of(constructor("PrimTM", "BoxWR", List.of("int", "lifted")))),
          new Object[] {o1}, new long[] {41L},
          got -> got instanceof Con c && c.wordCount() == 1 && c.word(0) == 41L
              && c.refCount() == 1 && c.ref(0) == o1);
      // Nullary body: no payload means no scalar lane.
      // Recursive so the standard thunk stays lazy (a bare ConE would go eager).
      checkNegativeFixture("prim.negative.nullary",
          new NegFixture("PrimTZ", List.of(formal("s", List.of())), List.of(),
              recLets(
                  List.of(thunkBind("t", kone("PrimTZ", "Unit", List.of()), List.of())),
                  app(lid("t"), List.of())),
              List.of(constructor("PrimTZ", "Unit", List.of()))),
          new Object[0], new long[0], got -> got instanceof Con);
    });
  }

  // regression: with the gate off, the scalar fixture emits unchanged
  // standard thunks and evaluates to the same value as the flag-on run.
  private static void regressionFlagOff() throws Exception {
    Fixture w1 = new Fixture("PrimT10",
        List.of(formal("w", List.of("int")), formal("r", List.of("lifted")),
            formal("s", List.of())),
        List.of("int", "lifted"),
        letBind("t",
            polyCase(app(lid("r"), List.of()), "u",
                kone(SCALAR_MOD, "I#", List.of(var("w")))),
            app(lid("t"), List.of()), List.of("r", "w"), false),
        List.of(constructor(SCALAR_MOD, "I#", List.of("int"))), new Object[] {new Object()},
        new long[] {41L}, 41L);
    final Object[] flagOn = new Object[1];
    withFlag("true", () -> {
      Path work = Files.createTempDirectory("prim-reg-on-");
      Map<String, byte[]> files = compile(work, w1.module(), scalarDoc(w1));
      flagOn[0] = runEntry(linkFixture(files, w1), w1.refs(), w1.words());
    });
    withFlag(null, () -> {
      Path work = Files.createTempDirectory("prim-reg-off-");
      Map<String, byte[]> files = compile(work, w1.module(), scalarDoc(w1));
      byte[] bytes = classBytes(files, w1.module());
      verifyClass("prim.regression.off", bytes);
      String internal = "hs/main/" + w1.module();
      new Loader(classesOnly(files)).verify(internal, internal);
      PrimRefs scanned = scanClass(bytes);
      check("prim.regression.off-no-prim-factory", scanned.primFactories().isEmpty(),
          String.valueOf(scanned.primFactories()));
      check("prim.regression.off-no-prim-lane", !scanned.hasWithPrimResult(),
          "withPrimResult emitted with the gate off");
      long stdFactories = 0;
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        for (Instruction ins : instructions(m)) {
          if (ins instanceof InvokeInstruction ii
              && "ghcjvm/rts/Thunk".equals(ii.method().owner().asInternalName())
              && "ofWord1Ref1".equals(ii.method().name().stringValue())) {
            stdFactories++;
          }
        }
      }
      check("prim.regression.off-std-factory", stdFactories == 1,
          "ofWord1Ref1 calls=" + stdFactories);
      Object got = runEntry(linkFixture(files, w1), w1.refs(), w1.words());
      check("prim.regression.off-eval",
          got instanceof Con.W1 w && w.w0 == w1.want(), String.valueOf(got));
      check("prim.regression.value-parity",
          got instanceof Con.W1 wOff && flagOn[0] instanceof Con.W1 wOn
              && wOff.w0 == wOn.w0,
          "off=" + got + " on=" + flagOn[0]);
    });
  }
}

