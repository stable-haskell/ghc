// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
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

    for (String shape : List.of("void-ref", "ref-void-void")) {
      refused("residual boundary " + shape, compile(work, document("Bad" + shape.replace("-", ""), false, "lifted", shape, false)), "entry");
    }
    // Hello205 uniform rule: known surplus [W,V] migrates refused ->
    // admitted (lane-kind agnostic, same void-deepest discipline).
    Map<String, byte[]> wvTailFiles = compile(work, document("WVtail", false, "lifted", "word-void", false));
    admitted("migrated residual word-void tail", wvTailFiles, "entry");
    executeWordVoid("word-void tail", entry(wvTailFiles, "WVtail"), 32, 107);
    Map<String, byte[]> wvCaseFiles = compile(work, document("WVcase", true, "lifted", "word-void", false));
    admitted("migrated residual word-void non-tail", wvCaseFiles, "entry");
    executeWordVoid("word-void non-tail continuation", entry(wvCaseFiles, "WVcase"), 32, 110);
    for (String result : List.of("int", "unlifted", "missing", "multiple")) {
      refused("immediate result boundary " + result, compile(work, document("Result" + result, false, result, "ref-void", false)), "entry");
    }
    s6(work);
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

  private static void executeWordVoid(String name, Info entry, int limit, long expected) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Effect effect = new Effect(order); WordStage stage = new WordStage(effect, order);
    Fiber f = start(entry, limit, payload, stage.self);
    int status = Dispatcher.run(f);
    check(name + " returns expected word with checked extents status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.w[0] == expected);
    check(name + " applies WORD then VOID", order.equals(List.of("word", "void")));
    check(name + " word stage and effect each run once", stage.calls == 1 && effect.calls == 1);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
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

  // ============================================================ S6 unknown REF+VOID

  private static void s6(Path work) throws Exception {
    // ka6 shape: unknown/local target applied to exactly [nonzero ref,
    // zero-width]. Failing-first: ka6 link refused this shape verbatim on
    // the parent tip (collectExceptionAnnotation1 tail-calls ds with
    // [sat, void#]), and FAct.u pinned the mixed refusal until S6.
    Info tail = s6entry(compile(work, s6doc("S6tail", "tail", List.of("lifted"))), "S6tail", 3,
        List.of("lifted", "lifted"), List.of("lifted"));
    executeS6Direct("S6 tail direct formal2", tail, 32);
    executeS6Direct("S6 exact tail stack limit", tail, 2);
    executeS6Pap("S6 tail captured pap formal3", tail, 32);
    executeS6Residual("S6 tail residual formal3", tail, 32);
    executeS6Action("S6 tail ref-stage returns action", tail, 32);
    executeS6Thunk("S6 tail thunk forced once", tail, 32);
    executeS6Int("S6 tail int result, no guard", s6entry(compile(work, s6doc("S6int", "tail", List.of("int"))), "S6int", 3,
        List.of("lifted", "lifted"), List.of("int")), 32);
    Info kase = s6entry(compile(work, s6caseDoc("S6case")), "S6case", 5,
        List.of("lifted", "lifted", "lifted", "int"), List.of("int"));
    executeS6Saved("S6 non-tail saved REF+WORD", kase, 32);
    executeS6Saved("S6 exact non-tail stack limit", kase, 4);
    s6overflow(tail, 1);
    s6overflowCase(kase, 3);
    executeS6InitialData("S6 initial DATA named fault", tail);
    executeS6ReturnedData("S6 returned DATA named fault", tail);
    for (String kind : List.of("voidref", "extravv", "knownlocal")) {
      refused("S6 preserved refusal " + kind, compile(work, s6doc("S6bad" + kind, kind, List.of("lifted"))), "entry");
    }
    // Stale pre-Q2 pin: exact unknown single-VOID was admitted by Q2
    // (7cebe1ed; S1-VK thE proves the adopted behavior) without updating
    // this check, so it already failed before the Hello205 uniform rule.
    // Migrated to admitted with a saturation leg (no behavior change).
    Map<String, byte[]> loneFiles = compile(work, s6doc("S6lone", "lone", List.of("lifted")));
    admitted("migrated S6 lone single-VOID (stale pre-Q2 pin)", loneFiles, "entry");
    executeS6Lone("S6 lone single void saturates",
        s6entry(loneFiles, "S6lone", 3, List.of("lifted", "lifted"), List.of("lifted")), 32);
    // Hello205 uniform rule: unknown [W,V], [R,R,V], and [W,R,V] migrate
    // refused -> admitted (lane-kind agnostic, same void-deepest
    // discipline). The [W,R,V] leg pins the production $witerFrames
    // shape with positional sentinels.
    Map<String, byte[]> wvFiles = compile(work, s6doc("S6wv", "wordvoid", List.of("lifted")));
    admitted("migrated S6 wordvoid [W,V]", wvFiles, "entry");
    executeS6WordVoid("S6 wordvoid word then void",
        s6entry(wvFiles, "S6wv", 3, List.of("lifted", "lifted"), List.of("lifted")), 32);
    Map<String, byte[]> e3Files = compile(work, s6doc("S6e3", "extra3", List.of("lifted")));
    admitted("migrated S6 extra3 [R,R,V]", e3Files, "entry");
    executeS6Extra3("S6 extra3 both refs then void",
        s6entry(e3Files, "S6e3", 3, List.of("lifted", "lifted"), List.of("lifted")), 32);
    Map<String, byte[]> wrvFiles = compile(work, s6doc("S6wrv", "wordrefvoid", List.of("lifted")));
    admitted("migrated S6 wordrefvoid [W,R,V]", wrvFiles, "entry");
    executeS6WordRefVoid("S6 wordrefvoid word ref then void",
        s6entry(wrvFiles, "S6wrv", 3, List.of("lifted", "lifted"), List.of("lifted")), 32);
  }

  private static Map<String, Object> s6doc(String module, String kind, List<String> results) {
    Object body;
    switch (kind) {
      case "tail", "intres" -> body = app(id(null, "fun"), List.of(var("payload"), var("state")));
      case "voidref" -> body = app(id(null, "fun"), List.of(var("state"), var("payload")));
      case "wordvoid" -> body = app(id(null, "fun"), List.of(number("9"), var("state")));
      case "wordrefvoid" -> body = app(id(null, "fun"), List.of(number("9"), var("payload"), var("state")));
      case "extra3" -> body = app(id(null, "fun"), List.of(var("payload"), var("payload"), var("state")));
      case "extravv" -> body = app(id(null, "fun"), List.of(var("payload"), var("state"), var("state")));
      case "lone" -> body = app(id(null, "fun"), List.of(var("state")));
      case "knownlocal" -> body = Map.of("e", "let-no-escape", "rec", false, "binds", List.of(Map.of(
          "binder", binder("f", List.of("lifted")),
          "rhs", Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(), "args", List.of(binder("x", List.of("lifted"))), "body", app(id(null, "x"), List.of())))),
          "body", app(id(null, "f"), List.of(var("payload"), var("state"))));
      default -> throw new IllegalArgumentException(kind);
    }
    List<Object> bindings = List.of(binding(module, "entry",
        List.of(binder("fun", List.of("lifted")), binder("payload", List.of("lifted")), binder("state", List.of())),
        body, results));
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"), Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "known-rv-node-check")), Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())), Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings), Map.entry("constructors", List.of()), Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }

  private static Map<String, Object> s6caseDoc(String module) {
    // Non-tail over the residual pap (WHNF scrutinee): the continuation
    // saves a REF (marker, applied next) and a WORD (w, primop operand).
    // The inner case scrutinizes the saturated application (a Con value
    // the action returns untouched); bare var is not a valid scrutinee.
    Object body = Map.of("e", "case", "scrut", app(id(null, "fun"), List.of(var("payload"), var("state"))),
        "binder", binder("scrut", List.of("lifted")), "alt_type", Map.of("t", "poly"),
        "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
            "rhs", Map.of("e", "case", "scrut", app(id(null, "scrut"), List.of(var("marker"))),
                "binder", binder("m", List.of("lifted")),
                "alt_type", Map.of("t", "poly"), "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
                    "rhs", Map.of("e", "op", "op", Map.of("k", "primop", "name", "+#"), "args", List.of(var("w"), number("1")), "result_reps", List.of("int"))))))));
    List<Object> bindings = List.of(binding(module, "entry",
        List.of(binder("fun", List.of("lifted")), binder("payload", List.of("lifted")), binder("state", List.of()),
            binder("marker", List.of("lifted")), binder("w", List.of("int"))),
        body, List.of("int")));
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"), Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "known-rv-node-check")), Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())), Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings), Map.entry("constructors", List.of()), Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }

  private static Info s6entry(Map<String, byte[]> files, String module, int arity, List<String> args, List<String> results) throws Exception {
    return new Linker(files).link(module, "entry", arity, args, results);
  }

  private static Fiber s6start(Info entry, int limit, Object target, Object payload) {
    Fiber f = new Fiber(1000, limit, true); f.pushInfo(Stop.frame(0, 1));
    f.r[0] = target; f.r[1] = payload; f.next = entry;
    return f;
  }

  private static Fiber s6startInt(Info entry, int limit, Object target, Object payload) {
    Fiber f = new Fiber(1000, limit, true); f.pushInfo(Stop.frame(1, 0));
    f.r[0] = target; f.r[1] = payload; f.next = entry;
    return f;
  }

  private static void executeS6Direct(String name, Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Dummy2 dummy = new Dummy2(order);
    Fiber f = s6start(entry, limit, dummy.self, payload);
    int status = Dispatcher.run(f);
    check(name + " saturates and runs status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] == Dummy2.SENTINEL);
    check(name + " dummy runs once on the payload", dummy.calls == 1 && order.equals(List.of("dummy2")) && dummy.received == payload);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6Pap(String name, Info entry, int limit) {
    // Captured-PAP preservation: formal-3 (REF,REF,VOID) target with one
    // distinct REF preapplied, then the entry applies [new payload, VOID].
    Object captured = new Object(); Object payload = new Object(); List<String> order = new ArrayList<>();
    Dummy3 dummy = new Dummy3(order);
    Pap pap = (Pap) Pap.ofFunction(dummy.self).applyRef(captured);
    Fiber f = s6start(entry, limit, pap, payload);
    int status = Dispatcher.run(f);
    check(name + " saturates captured pap status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && pap.arityLeft == 2 && f.r[0] == captured);
    check(name + " preserves captured ref and new payload, effect once", dummy.calls == 1 && order.equals(List.of("dummy3")) && dummy.received0 == captured && dummy.received1 == payload);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6Residual(String name, Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Dummy3 dummy = new Dummy3(order);
    Fiber f = s6start(entry, limit, dummy.self, payload);
    int status = Dispatcher.run(f);
    check(name + " returns residual pap status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] instanceof Pap pap && pap.arityLeft == 1);
    check(name + " runs no action", dummy.calls == 0 && order.isEmpty());
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6Action(String name, Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    ActionFun action = new ActionFun(order);
    RefRet refret = new RefRet(payload, action, order);
    Fiber f = s6start(entry, limit, refret.self, payload);
    int status = Dispatcher.run(f);
    check(name + " runs the returned action status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] == ActionFun.SENTINEL);
    check(name + " ref then action run once each", refret.calls == 1 && action.calls == 1 && order.equals(List.of("refret", "action")));
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6Thunk(String name, Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Dummy2 dummy = new Dummy2(order);
    ForceOnce force = new ForceOnce(dummy.self, order);
    Thunk thunk = new Thunk(force.self);
    Fiber f = s6start(entry, limit, thunk, payload);
    int status = Dispatcher.run(f);
    check(name + " forces then saturates status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] == Dummy2.SENTINEL);
    check(name + " thunk forced once, dummy runs on payload", force.calls == 1 && dummy.calls == 1 && dummy.received == payload);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6Lone(String name, Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Dummy1 dummy = new Dummy1(order);
    Fiber f = s6start(entry, limit, dummy.self, payload);
    int status = Dispatcher.run(f);
    check(name + " saturates and runs status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] == Dummy1.SENTINEL);
    check(name + " dummy runs once", dummy.calls == 1 && order.equals(List.of("dummy1")));
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6WordVoid(String name, Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    Dummy1W dummy = new Dummy1W(order);
    Fiber f = s6start(entry, limit, dummy.self, payload);
    int status = Dispatcher.run(f);
    check(name + " saturates and runs status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] == Dummy1W.SENTINEL);
    check(name + " dummy runs once on the word 9", dummy.calls == 1 && order.equals(List.of("dummy1w")) && dummy.received == 9);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6Extra3(String name, Info entry, int limit) {
    // Same-var double application: both lanes must deliver (else the
    // formal-3 target never saturates and no action runs); lane ORDER is
    // unobservable with identical sentinels and stays pinned by rrvE in
    // CompilerAbiCheck with distinct sentinels.
    Object payload = new Object(); List<String> order = new ArrayList<>();
    ActionFun action = new ActionFun(order);
    RefRet2 refret = new RefRet2(payload, action, order);
    Fiber f = s6start(entry, limit, refret.self, payload);
    int status = Dispatcher.run(f);
    check(name + " runs the returned action status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] == ActionFun.SENTINEL);
    check(name + " both refs delivered then action runs once each", refret.calls == 1 && action.calls == 1 && order.equals(List.of("refret2", "action")) && refret.received0 == payload && refret.received1 == payload);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6WordRefVoid(String name, Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    ActionFun action = new ActionFun(order);
    WordRefRet stage = new WordRefRet(payload, action, order);
    Fiber f = s6start(entry, limit, stage.self, payload);
    int status = Dispatcher.run(f);
    check(name + " runs the returned action status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.r[0] == ActionFun.SENTINEL);
    check(name + " word 9 and ref delivered positionally then action runs once each", stage.calls == 1 && action.calls == 1 && order.equals(List.of("wordrefret", "action")) && stage.receivedW == 9 && stage.receivedR == payload);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6Int(String name, Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    IntRet2 dummy = new IntRet2(order);
    Fiber f = s6startInt(entry, limit, dummy.self, payload);
    int status = Dispatcher.run(f);
    check(name + " returns int status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.w[0] == 42);
    check(name + " dummy runs once", dummy.calls == 1 && order.equals(List.of("intret2")));
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6Saved(String name, Info entry, int limit) {
    // The payload is a Con: the saturated action returns r[0] untouched,
    // so the inner scrutinee stays WHNF-enterable.
    Object payload = con42(); Object marker = con42(); List<String> order = new ArrayList<>();
    Dummy3 dummy = new Dummy3(order);
    Fiber f = new Fiber(1000, limit, true); f.pushInfo(Stop.frame(1, 0));
    f.r[0] = dummy.self; f.r[1] = payload; f.r[2] = marker; f.w[0] = 42; f.next = entry;
    int status = Dispatcher.run(f);
    check(name + " observes saved lanes status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.w[0] == 43);
    check(name + " saturates through continuation with distinct saved lanes", dummy.calls == 1 && order.equals(List.of("dummy3")) && dummy.received0 == payload && dummy.received1 == marker);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void s6overflow(Info entry, int limit) {
    Object payload = new Object(); List<String> order = new ArrayList<>(); Dummy2 dummy = new Dummy2(order);
    Fiber f = s6start(entry, limit, dummy.self, payload);
    int status = Dispatcher.run(f);
    check("S6 reserve boundary limit=" + limit + " raises stack overflow", status == Abi.FAULT && f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag()));
    check("S6 reserve boundary limit=" + limit + " runs no action", dummy.calls == 0 && order.isEmpty());
    check("S6 reserve boundary limit=" + limit + " unwinds marker and payload", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void s6overflowCase(Info entry, int limit) {
    Object payload = con42(); List<String> order = new ArrayList<>(); Dummy3 dummy = new Dummy3(order);
    Fiber f = new Fiber(1000, limit, true); f.pushInfo(Stop.frame(1, 0));
    f.r[0] = dummy.self; f.r[1] = payload; f.r[2] = con42(); f.w[0] = 42; f.next = entry;
    int status = Dispatcher.run(f);
    check("S6 case reserve boundary limit=" + limit + " raises stack overflow", status == Abi.FAULT && f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag()));
    check("S6 case reserve boundary limit=" + limit + " runs no action", dummy.calls == 0 && order.isEmpty());
    check("S6 case reserve boundary limit=" + limit + " unwinds segment", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void executeS6InitialData(String name, Info entry) {
    Object payload = new Object();
    Fiber f = s6start(entry, 32, con42(), payload);
    int status = Dispatcher.run(f);
    check(name + " faults status=" + status, status == Abi.FAULT && f.faultMessage() != null && f.faultMessage().contains("apply of non-function"));
  }

  private static void executeS6ReturnedData(String name, Info entry) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    RetData dummy = new RetData(payload, order);
    Fiber f = s6start(entry, 32, dummy.self, payload);
    int status = Dispatcher.run(f);
    check(name + " faults status=" + status, status == Abi.FAULT && f.faultMessage() != null && f.faultMessage().contains("apply of void# to a non-function value"));
    check(name + " ref stage ran once", dummy.calls == 1 && order.equals(List.of("retdata")));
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
    admitted("migrated FAct.u unknown REF+VOID", act, "u");
    Info ulink = new Linker(act).link("FAct", "u", 2, List.of("lifted", "lifted"), List.of("lifted"));
    check("migrated FAct.u links", ulink != null);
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
  private static final class WordStage extends Code {
    private final Effect effect; private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "word-stage", 1, 0, 1, 0, 0);
    WordStage(Effect effect, List<String> order) { this.effect = effect; this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++;
      if (f.w[0] != 9) { return f.fault("WORD stage received wrong word/application order"); }
      order.add("word"); f.r[0] = effect.self; return Abi.RETURN;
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
  private static Con con42() {
    return Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {42}, new Object[0]);
  }
  private static final class Dummy3 extends Code {
    private final List<String> order; int calls; Object received0; Object received1;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "dummy3", 0, 2, 3, 0, 0);
    Dummy3(List<String> order) { this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++; order.add("dummy3"); received0 = f.r[0]; received1 = f.r[1]; f.r[1] = null; return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static final class RefRet extends Code {
    private final Object payload; private final ActionFun action; private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "refret", 0, 1, 1, 0, 0);
    RefRet(Object payload, ActionFun action, List<String> order) { this.payload = payload; this.action = action; this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++;
      if (f.r[0] != payload) { return f.fault("REF stage received wrong payload"); }
      order.add("refret"); f.r[0] = action.self; return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static final class Dummy1W extends Code {
    static final Object SENTINEL = new Object();
    private final List<String> order; int calls; long received = -1;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "dummy1w", 1, 0, 2, 0, 0);
    Dummy1W(List<String> order) { this.order = order; }
    @Override public int run(int label, Fiber f) { calls++; order.add("dummy1w"); received = f.w[0]; f.r[0] = SENTINEL; return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }
  private static final class RefRet2 extends Code {
    // Formal-2: saturates on the two refs, records them, and returns a Pap
    // over the action; the trailing void then enters that Pap (mirrors
    // S6XK2/m2). A formal-3 would consume the void in saturation and
    // return the action unentered instead.
    private final Object payload; private final ActionFun action; private final List<String> order; int calls;
    Object received0; Object received1;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "refret2", 0, 2, 2, 0, 0);
    RefRet2(Object payload, ActionFun action, List<String> order) { this.payload = payload; this.action = action; this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++; received0 = f.r[0]; received1 = f.r[1];
      if (received0 != payload || received1 != payload) { return f.fault("REFRET2 received wrong payloads"); }
      order.add("refret2"); f.r[0] = Pap.ofFunction(action.self); f.r[1] = null; return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static final class WordRefRet extends Code {
    // Formal-2 (W,R): saturates on word+ref, records both lanes, and
    // returns a Pap over the action; the trailing void then enters that
    // Pap (mirrors S6XK2/m2 for the production $witerFrames shape).
    private final Object payload; private final ActionFun action; private final List<String> order; int calls;
    long receivedW = -1; Object receivedR;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "wordrefret", 1, 1, 2, 0, 0);
    WordRefRet(Object payload, ActionFun action, List<String> order) { this.payload = payload; this.action = action; this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++; receivedW = f.w[0]; receivedR = f.r[0];
      if (receivedW != 9 || receivedR != payload) { return f.fault("WORDREFRET received wrong lanes"); }
      order.add("wordrefret"); f.r[0] = Pap.ofFunction(action.self); return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static final class ActionFun extends Code {
    static final Object SENTINEL = new Object();
    private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "action", 0, 0, 1, 0, 0);
    ActionFun(List<String> order) { this.order = order; }
    @Override public int run(int label, Fiber f) { calls++; order.add("action"); f.r[0] = SENTINEL; return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }
  private static final class ForceOnce extends Code {
    private final Info target; private final List<String> order; int calls;
    private final Info self = Info.thunk(this, 0, "force-once");
    ForceOnce(Info target, List<String> order) { this.target = target; this.order = order; }
    @Override public int run(int label, Fiber f) { calls++; order.add("force"); f.r[0] = target; return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }
  private static final class RetData extends Code {
    private final Object payload; private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "retdata", 0, 1, 1, 0, 0);
    RetData(Object payload, List<String> order) { this.payload = payload; this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++;
      if (f.r[0] != payload) { return f.fault("REF stage received wrong payload"); }
      order.add("retdata"); f.r[0] = con42(); return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static final class IntRet2 extends Code {
    private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "intret2", 0, 1, 2, 0, 0);
    IntRet2(List<String> order) { this.order = order; }
    @Override public int run(int label, Fiber f) { calls++; order.add("intret2"); f.w[0] = 42; f.r[0] = null; return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }
  private static void check(String name, boolean condition) {
    if (!condition) { throw new AssertionError(name); }
    checks++; System.out.println("PASS " + name);
  }
}
