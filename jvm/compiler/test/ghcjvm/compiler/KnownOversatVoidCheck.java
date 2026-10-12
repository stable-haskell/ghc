// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/** Narrow generated-node checks. Native/schema qualification is separate. */
public final class KnownOversatVoidCheck {
  private KnownOversatVoidCheck() {}
  private static int checks;

  public static void main(String[] args) throws Exception {
    Path fixtures = Path.of(args[0]);
    Path work = Files.createTempDirectory("known-oversat-void-");
    Info tail = entry(compile(work, document("RVtail", false, "lifted", "ref-void", false)), "RVtail");
    execute("tail", tail, 32, 107);
    Info nonTail = entry(compile(work, document("RVcase", true, "lifted", "ref-void", false)), "RVcase");
    execute("non-tail continuation", nonTail, 32, 110);
    execute("exact tail stack limit", tail, 4, 107);
    execute("exact non-tail stack limit", nonTail, 5, 110);
    for (int limit : new int[] {1, 2, 3}) { overflow(tail, limit); }
    overflow(nonTail, 4);

    // ka5 shape: known call returning lifted with a single surplus VOID.
    // Migrated from refused (S4) to admitted; same execution discipline.
    // pick returns fun unentered as a pap (unknown undersat app); the
    // marker-only void frame delivers the void through Apply.applyVoid,
    // which decrements by exactly one and enters at saturation.
    Info svTail = entry(compile(work, document("SVtail", false, "lifted", "single-void", false)), "SVtail", "lifted");
    executeVoidSaturated("single-void tail saturated action", svTail, 32);
    executeVoidSaturated("single-void exact tail stack limit", svTail, 2);
    executeVoidPap("single-void tail residual pap", svTail, 2);
    Info svCase = entry(compile(work, document("SVcase", true, "lifted", "single-void", false)), "SVcase", "lifted");
    executeVoidCase("single-void non-tail continuation", svCase, 4);
    executeVoidCase("single-void exact non-tail stack limit", svCase, 4);
    overflowVoid(svTail, 1);
    overflowVoid(svCase, 3);

    for (String shape : List.of("void-ref", "ref-void-void", "word-void")) {
      refused("residual boundary " + shape, compile(work, document("Bad" + shape.replace("-", ""), false, "lifted", shape, false)), "entry");
    }
    for (String result : List.of("int", "unlifted", "missing", "multiple")) {
      refused("immediate result boundary " + result, compile(work, document("Result" + result, false, result, "ref-void", false)), "entry");
    }
    refused("generic target remains refused", compile(work, document("GenericRV", false, "lifted", "ref-void", true)), "entry");
    protectedRefusals(fixtures);
    System.out.println("KnownOversatVoidCheck: " + checks + " checks passed");
  }

  private static Map<String, Object> id(String module, String name) {
    return module == null ? Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0)
        : Map.of("entity", "binding", "unit", "main", "module", module, "ns", "v", "name", name);
  }
  private static Map<String, Object> var(String name) { return Map.of("var", id(null, name)); }
  private static Map<String, Object> number(String n) { return Map.of("lit", Map.of("l", "number", "type", "int", "value", n)); }
  private static Map<String, Object> binder(String name, List<String> reps) { return Map.of("id", id(null, name), "reps", reps); }
  private static Map<String, Object> app(Map<String, Object> fun, List<?> args) { return Map.of("e", "app", "fun", fun, "args", args); }
  private static Map<String, Object> binding(String module, String name, List<?> formals, Object body, Object results) {
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(), "args", formals, "body", body));
    if (results != null) { rhs.put("type_reps", results); }
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of("binder",
        Map.of("id", id(module, name), "reps", List.of("lifted"), "exported", true), "rhs", rhs)));
  }

  private static Map<String, Object> document(String module, boolean nonTail, String immediate, String shape, boolean generic) {
    Object results = immediate.equals("missing") ? null : immediate.equals("multiple") ? List.of("lifted", "lifted") : List.of(immediate);
    Object picked = app(id(null, "fun"), List.of());
    if (immediate.equals("int")) { picked = Map.of("e", "lit", "lit", Map.of("l", "number", "type", "int", "value", "1")); }
    List<Object> actuals = new ArrayList<>(List.of(var("marker"), var("fun")));
    switch (shape) {
      case "ref-void" -> actuals.addAll(List.of(var("payload"), var("state")));
      case "single-void" -> actuals.add(var("state"));
      case "void-ref" -> actuals.addAll(List.of(var("state"), var("payload")));
      case "ref-void-void" -> actuals.addAll(List.of(var("payload"), var("state"), var("state")));
      case "word-void" -> actuals.addAll(List.of(number("9"), var("state")));
      default -> throw new IllegalArgumentException(shape);
    }
    Object body = generic ? app(id(null, "fun"), List.of(var("payload"), var("state"))) : app(id(module, "pick"), actuals);
    boolean voidOnly = shape.equals("single-void");
    if (nonTail && !voidOnly) {
      body = Map.of("e", "case", "scrut", body, "binder", binder("result", List.of("int")),
          "alt_type", Map.of("t", "prim", "rep", "int"), "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
              "rhs", Map.of("e", "op", "op", Map.of("k", "primop", "name", "+#"), "args", List.of(var("result"), number("3")), "result_reps", List.of("int")))));
    }
    if (nonTail && voidOnly) {
      body = Map.of("e", "case", "scrut", body, "binder", binder("scrut", List.of("lifted")),
          "alt_type", Map.of("t", "poly"), "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
              "rhs", app(id(null, "scrut"), List.of(var("marker"))))));
    }
    Object entryResults = voidOnly ? List.of("lifted") : List.of("int");
    List<Object> bindings = List.of(binding(module, "pick", List.of(binder("marker", List.of("lifted")), binder("fun", List.of("lifted"))), picked, results),
        binding(module, "entry", List.of(binder("marker", List.of("lifted")), binder("fun", List.of("lifted")), binder("payload", List.of("lifted")), binder("state", List.of())), body, entryResults));
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"), Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "known-rv-node-check")), Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())), Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings), Map.entry("constructors", List.of()), Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, Map<String, Object> doc) throws Exception {
    Path path = work.resolve(((String) Json.obj(doc.get("module"), "module").get("name")) + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static Info entry(Map<String, byte[]> files, String module) throws Exception {
    return entry(files, module, "int");
  }

  private static Info entry(Map<String, byte[]> files, String module, String result) throws Exception {
    return new Linker(files).link(module, "entry", 4, List.of("lifted", "lifted", "lifted"), List.of(result));
  }

  private static void execute(String name, Info entry, int limit, long expected) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Effect effect = new Effect(order); RefStage stage = new RefStage(payload, effect, order);
    Fiber f = start(entry, limit, payload, stage.self);
    int status = Dispatcher.run(f);
    check(name + " returns expected word with checked extents status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.w[0] == expected);
    check(name + " applies REF then VOID", order.equals(List.of("ref", "void")));
    check(name + " reference stage and effect each run once", stage.calls == 1 && effect.calls == 1);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static Fiber start(Info entry, int limit, Object payload, Info function) {
    Fiber f = new Fiber(1000, limit, true); f.pushInfo(Stop.frame(1, 0));
    f.r[0] = new Object(); f.r[1] = function; f.r[2] = payload; f.next = entry;
    return f;
  }

  private static Fiber startVoid(Info entry, int limit, Object payload, Info function) {
    Fiber f = new Fiber(1000, limit, true); f.pushInfo(Stop.frame(0, 1));
    f.r[0] = new Object(); f.r[1] = function; f.r[2] = payload; f.next = entry;
    return f;
  }

  private static void executeVoidSaturated(String name, Info entry, int limit) {
    // Valid void-effect formal-1/0-payload function: the void saturates the
    // pap (arityLeft 1 -> 0) and the action runs.
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Dummy1 dummy = new Dummy1(order);
    Fiber f = startVoid(entry, limit, payload, dummy.self);
    int status = Dispatcher.run(f);
    check(name + " saturates and runs status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] == Dummy1.SENTINEL);
    check(name + " dummy runs once", dummy.calls == 1 && order.equals(List.of("dummy1")));
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeVoidPap(String name, Info entry, int limit) {
    // Formal-2 (VOID then REF)/one-payload function: the void leaves a
    // residual pap with arityLeft 1; nothing runs.
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Dummy2 dummy = new Dummy2(order);
    Fiber f = startVoid(entry, limit, payload, dummy.self);
    int status = Dispatcher.run(f);
    check(name + " returns residual pap status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] instanceof Pap pap && pap.arityLeft == 1);
    check(name + " runs no action", dummy.calls == 0 && order.isEmpty());
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeVoidCase(String name, Info entry, int limit) {
    // Non-tail over the residual pap (WHNF-enterable scrutinee): the
    // continuation saturates it with the marker and the action runs.
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Dummy2 dummy = new Dummy2(order);
    Fiber f = startVoid(entry, limit, payload, dummy.self);
    Object marker = f.r[0];
    int status = Dispatcher.run(f);
    check(name + " saturates pap to sentinel status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] == Dummy2.SENTINEL);
    check(name + " dummy runs once on the marker", dummy.calls == 1 && order.equals(List.of("dummy2")) && dummy.received == marker);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void overflowVoid(Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>(); Dummy1 dummy = new Dummy1(order);
    Fiber f = startVoid(entry, limit, payload, dummy.self);
    int status = Dispatcher.run(f);
    check("single-void reserve boundary limit=" + limit + " raises stack overflow", status == Abi.FAULT && f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag()));
    check("single-void reserve boundary limit=" + limit + " runs no action", dummy.calls == 0 && order.isEmpty());
    check("single-void reserve boundary limit=" + limit + " unwinds marker and payload", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void overflow(Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>(); Effect effect = new Effect(order);
    RefStage stage = new RefStage(payload, effect, order); Fiber f = start(entry, limit, payload, stage.self);
    int status = Dispatcher.run(f);
    check("reserve boundary limit=" + limit + " raises stack overflow", status == Abi.FAULT && f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag()));
    check("reserve boundary limit=" + limit + " runs no action", stage.calls == 0 && effect.calls == 0 && order.isEmpty());
    check("reserve boundary limit=" + limit + " unwinds marker and payload", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void refused(String name, Map<String, byte[]> files, String binding) throws Exception {
    boolean found = false;
    for (var file : files.entrySet()) {
      if (!file.getKey().endsWith(".link.json")) { continue; }
      Map<String, Object> manifest = Json.obj(Json.parse(file.getValue()), "manifest");
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        if (Json.obj(item.get("id"), "id").get("name").equals(binding)) { found |= item.get("kind").equals("refused"); }
      }
    }
    check(name + " remains refused", found);
  }

  private static void admitted(String name, Map<String, byte[]> files, String binding) throws Exception {
    boolean found = false;
    for (var file : files.entrySet()) {
      if (!file.getKey().endsWith(".link.json")) { continue; }
      Map<String, Object> manifest = Json.obj(Json.parse(file.getValue()), "manifest");
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        if (Json.obj(item.get("id"), "id").get("name").equals(binding)) { found |= item.get("kind").equals("function"); }
      }
    }
    check(name + " lowers to function", found);
  }

  private static void protectedRefusals(Path fixtures) throws Exception {
    // ka5 shape (known + surplus single VOID) migrated S4-refused -> admitted.
    admitted("migrated ZUser.g single VOID", Main.compile(List.of(fixtures.resolve("ZUser.jstg.json"))), "g");
    Map<String, byte[]> callerV = Main.compile(List.of(fixtures.resolve("FCallee.jstg.json"), fixtures.resolve("FCallerV.jstg.json")));
    admitted("migrated FCallerV.g cross-module", callerV, "g");
    refused("protected FCallerV.entry int result", callerV, "entry");
    admitted("migrated FCallerR.h realWorld void", Main.compile(List.of(fixtures.resolve("FCallee.jstg.json"), fixtures.resolve("FCallerR.jstg.json"))), "h");
    Map<String, byte[]> act = Main.compile(List.of(fixtures.resolve("FCallee.jstg.json"), fixtures.resolve("FAct.jstg.json")));
    admitted("migrated FAct.entry", act, "entry");
    admitted("preserved FAct.control void-formal exact", act, "control");
    control42(act);
    refused("protected FAct.u unknown callee", act, "u");
  }

  private static void control42(Map<String, byte[]> files) throws Exception {
    // The exact VOID-formal control: admitted (CompilerAbiCheck CF-1 proves
    // the same) and runs act void# to 42.
    Info control = new Linker(files).link("FAct", "control", 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(1000, 32, true);
    if (!f.reserve(0, 1)) { throw new AssertionError("control reserve: " + f.faultMessage()); }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 5;
    f.next = control;
    int status = Dispatcher.run(f);
    check("preserved FAct.control runs act void# to 42 status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.w[0] == 42);
    check("preserved FAct.control empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static final class RefStage extends Code {
    private final Object payload; private final Effect effect; private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "ref-stage", 0, 1, 1, 0, 0);
    RefStage(Object payload, Effect effect, List<String> order) { this.payload = payload; this.effect = effect; this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++;
      if (f.r[0] != payload) { return f.fault("REF stage received wrong payload/application order"); }
      order.add("ref"); f.r[0] = effect.self; return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static final class Dummy1 extends Code {
    static final Object SENTINEL = new Object();
    private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "dummy1", 0, 0, 1, 0, 0);
    Dummy1(List<String> order) { this.order = order; }
    @Override public int run(int label, Fiber f) { calls++; order.add("dummy1"); f.r[0] = SENTINEL; return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }
  private static final class Dummy2 extends Code {
    static final Object SENTINEL = new Object();
    private final List<String> order; int calls; Object received;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "dummy2", 0, 1, 2, 0, 0);
    Dummy2(List<String> order) { this.order = order; }
    @Override public int run(int label, Fiber f) { calls++; order.add("dummy2"); received = f.r[0]; f.r[0] = SENTINEL; return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }
  private static final class Effect extends Code {
    private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "void-effect", 0, 0, 1, 0, 0);
    Effect(List<String> order) { this.order = order; }
    @Override public int run(int label, Fiber f) { calls++; order.add("void"); f.w[0] = calls * 100L + 7; f.r[0] = null; return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }
  private static void check(String name, boolean condition) {
    if (!condition) { throw new AssertionError(name); }
    checks++; System.out.println("PASS " + name);
  }
}
