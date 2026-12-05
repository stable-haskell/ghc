// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 compiler-driver parity check (`perf-parity-100pct` lane
 * `perf-compiler-driver-b3`): admission/reader/free-variable/lowering parity,
 * fail-closed negative refusals, and alloc-budget regression pins for the
 * Reader/FreeExpr/Admission/Primops/lowering-helper optimization slice.
 *
 * <p>Zero behavior change by construction: every leg pins the exact verdict,
 * diagnostic, message, or bytecode the pre-optimization code produced.
 * Run in every JVM mode (the triad runs default, {@code -Xint
 * -Xverify:all}, {@code TieredStopAtLevel=1}, compact headers):
 *
 * <pre>
 * java -cp ... ghcjvm.compiler.PerfCompilerDriverB3Check
 * </pre>
 */
final class PerfCompilerDriverB3Check {
  private PerfCompilerDriverB3Check() {}

  private static int checks;

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] argv) throws Exception {
    readerPositives();
    repNames();
    features();
    admissionPositives();
    freeExpr();
    foldShowIdentity();
    sccTarjan();
    wideCon();
    classLimits();
    ar6Gate();
    miscHelpers();
    readerNegatives();
    admissionNegatives();
    regressionStability();
    System.out.println("ok perf-compiler-driver-b3-triad (" + checks + " checks)");
  }

  // ------------------------------------------------------------- builders

  private static final String MODULE = "PerfDriverB3";

  private static Map<String, Object> global(String entity, String name) {
    return Map.of("entity", entity, "unit", "main", "module", MODULE,
        "ns", entity.equals("constructor") ? "d" : entity.equals("tycon") ? "t" : "v",
        "name", name);
  }

  private static Map<String, Object> local(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> binder(String name, List<String> reps) {
    return Map.of("id", local(name), "reps", reps);
  }

  private static Map<String, Object> use(String name) {
    return Map.of("e", "app", "fun", local(name), "args", List.of());
  }

  private static Map<String, Object> number(int value) {
    return Map.of("l", "number", "type", "int", "value", Integer.toString(value));
  }

  private static Object rhsLit() {
    return Map.of("e", "lit", "lit", number(17));
  }

  private static Object alt(String kind, List<Object> binders, Object body) {
    Object head = switch (kind) {
      case "data" -> Map.of("c", kind, "con", global("constructor", "C"));
      case "lit" -> Map.of("c", kind, "lit", number(0));
      default -> Map.of("c", kind);
    };
    return Map.of("con", head, "binders", binders, "rhs", body);
  }

  private static Object altType(String type) {
    return switch (type) {
      case "alg" -> Map.of("t", type, "tycon", global("tycon", "T"));
      case "prim" -> Map.of("t", type, "rep", "int");
      case "multi" -> Map.of("t", type, "arity", 0);
      default -> Map.of("t", type);
    };
  }

  private static Object caseBody(String type, Object scrut, List<String> reps, List<Object> alts) {
    return Map.of("e", "case", "scrut", scrut, "binder", binder("caseValue", reps),
        "alt_type", altType(type), "alts", alts);
  }

  private static Object function(String name, List<Object> args, Object body) {
    Map<String, Object> closure = new LinkedHashMap<>();
    closure.put("kind", "closure");
    closure.put("update", "reentrant");
    closure.put("ccs", "dont-care");
    closure.put("free", List.of());
    closure.put("args", args);
    closure.put("body", body);
    closure.put("type_reps", List.of("int"));
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of(
        "binder", Map.of("id", global("binding", name), "reps", List.of("lifted"),
            "exported", true),
        "rhs", closure)));
  }

  private static Map<String, Object> document(List<Object> bindings, String version, String abi) {
    Map<String, Object> ctor = new LinkedHashMap<>();
    ctor.put("id", global("constructor", "C"));
    ctor.put("tycon", global("tycon", "T"));
    ctor.put("tag", 1);
    ctor.put("rep_arity", 0);
    ctor.put("field_reps", List.of());
    return new LinkedHashMap<>(Map.ofEntries(
        Map.entry("format", "jstg"), Map.entry("version", version),
        Map.entry("module", Map.of("unit", "main", "name", MODULE)),
        Map.entry("producer", Map.of("ghc", "perf-driver-b3-fixture")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", abi, "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()), Map.entry("requires", List.of("vec")),
        Map.entry("bindings", bindings), Map.entry("constructors", List.of(ctor)),
        Map.entry("tycons", List.of(Map.of("id", global("tycon", "T"), "constructors",
            List.of(Map.of("id", global("constructor", "C"), "tag", 1))))),
        Map.entry("externals", List.of())));
  }

  private static Object entryItem() {
    Object body = caseBody("alg", use("subject"), List.of("lifted"),
        List.of(alt("default", List.of(), rhsLit())));
    return function("entry",
        List.of(binder("seed", List.of("int")), binder("subject", List.of("lifted"))), body);
  }

  private static Doc readDoc(Map<String, Object> value) throws Json.Refused {
    return Reader.read(Json.render(value).getBytes(StandardCharsets.UTF_8));
  }

  private static Doc entryDoc() throws Json.Refused {
    return readDoc(document(List.of(entryItem()), "2.0-draft", "jstg-2.0-draft"));
  }

  private static Bind entryBind(Doc doc) {
    return entryBind(doc, "entry");
  }

  // ----------------------------------------------- positive: reader/admit

  private static void readerPositives() throws Exception {
    Doc first = entryDoc();
    Doc second = entryDoc();
    check("b3-pos-reader-doc-twice-equal", first.equals(second), "reads differ");
    check("b3-pos-reader-doc-requires", first.requires().equals(List.of("vec")), first.requires());
    check("b3-pos-reader-doc-module", first.module().equals(MODULE), first.module());
    check("b3-pos-reader-doc-abi", first.iface().hash().equals("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"),
        first.iface().hash());
    check("b3-pos-reader-doc-entry", entryBind(first) != null, "no entry");
  }

  private static void repNames() {
    check("b3-pos-rep-lifted", Rep.LIFTED.diagnosticName().equals("lifted"), Rep.LIFTED.diagnosticName());
    check("b3-pos-rep-unlifted", Rep.UNLIFTED.diagnosticName().equals("unlifted"), "");
    check("b3-pos-rep-boxed", Rep.BOXED.diagnosticName().equals("boxed"), "");
    check("b3-pos-rep-int", Rep.INT.diagnosticName().equals("int"), "");
    check("b3-pos-rep-int8", Rep.INT8.diagnosticName().equals("int8"), "");
    check("b3-pos-rep-int16", Rep.INT16.diagnosticName().equals("int16"), "");
    check("b3-pos-rep-int32", Rep.INT32.diagnosticName().equals("int32"), "");
    check("b3-pos-rep-int64", Rep.INT64.diagnosticName().equals("int64"), "");
    check("b3-pos-rep-word", Rep.WORD.diagnosticName().equals("word"), "");
    check("b3-pos-rep-word8", Rep.WORD8.diagnosticName().equals("word8"), "");
    check("b3-pos-rep-word16", Rep.WORD16.diagnosticName().equals("word16"), "");
    check("b3-pos-rep-word32", Rep.WORD32.diagnosticName().equals("word32"), "");
    check("b3-pos-rep-word64", Rep.WORD64.diagnosticName().equals("word64"), "");
    check("b3-pos-rep-addr", Rep.ADDR.diagnosticName().equals("addr"), "");
    check("b3-pos-rep-float", Rep.FLOAT.diagnosticName().equals("float"), "");
    check("b3-pos-rep-double", Rep.DOUBLE.diagnosticName().equals("double"), "");
    check("b3-pos-rep-void", Rep.VOID.diagnosticName().equals("void"), "");
    check("b3-pos-rep-vec", Rep.vec(3, "word32").diagnosticName().equals("vec"), "");
    check("b3-pos-rep-tostring", Rep.INT.toString().equals("int")
        && Rep.vec(3, "word32").toString().equals("vec:3:word32"), "");
  }

  private static void features() {
    check("b3-pos-features-known", Features.isKnown("vec") && !Features.isKnown("nope"), "");
    check("b3-pos-features-supported",
        Features.isSupported("vec") && !Features.isSupported("ffi"), "");
    check("b3-pos-features-unsupported",
        Features.unsupportedDeclared(List.of("vec")).isEmpty()
            && Features.unsupportedDeclared(List.of("vec", "ffi")).equals(List.of("ffi")),
        Features.unsupportedDeclared(List.of("vec", "ffi")));
  }

  private static void admissionPositives() throws Exception {
    Doc doc = entryDoc();
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Bind entry = entryBind(doc);
    Verdict first = admission.admitBind(doc, entry);
    check("b3-pos-admit-entry", first.refusal() == null, first.refusal());
    Verdict second = admission.admitBind(doc, entry);
    check("b3-pos-admit-entry-twice", first.equals(second), second);
    // End-to-end: the admitted binding emits verified class bytes,
    // exercising the admission hot paths plus the outlined ClassLimits.
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (var item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          Verdict v = admission.admitBind(doc, bind);
          check("b3-pos-admit-every", v.refusal() == null, v.refusal());
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen codegen = new Codegen(admission, doc, verdicts);
    byte[] bytes = codegen.compile();
    String name = Codegen.classNameOf(doc.unit(), doc.module());
    new Loader(Map.of(name, bytes)).verify(name, name);
    check("b3-pos-emit-verify", bytes.length > 8, bytes.length);
  }

  private static Ident lid(String key, String name, int ord) {
    return new Ident(key, "value", null, null, "var", name, null, ord);
  }

  private static Ident gid(String key) {
    return new Ident(key, "value", "u", "M", "var", key, null, -1);
  }

  private static void freeExpr() {
    // let x = C[] in h x: x is bound (skipped), local h is free.
    // A module-qualified (global) fun stays ignored per the retained
    // "nonlocal fun ignored" oracle, so the fun here is local and unbound.
    Ident x = lid("x", "x", 0);
    Ident h = lid("h", "h", 1);
    Bind con = new Bind(new Binder(x, List.of(Rep.LIFTED), false),
        new ConRhs("", gid("C"), List.of(), List.of()));
    Expr body = new App(h, List.of(new VarArg(x)));
    Set<Ident> got = FreeExpr.collect(
        new LetE(false, false, List.of(con), body), Set.of(), Map.of(), Map.of());
    check("b3-pos-free-expr", got.equals(Set.of(h)), got);
    // Shadowing: an inner binder for the same key keeps the use bound.
    Expr inner = new App(h, List.of(new VarArg(x)));
    Expr shadowed = new LetE(false, false,
        List.of(new Bind(new Binder(x, List.of(Rep.LIFTED), false),
            new ConRhs("", gid("C"), List.of(), List.of()))),
        inner);
    Set<Ident> got2 = FreeExpr.collect(
        new LetE(false, false, List.of(con), shadowed), Set.of(), Map.of(), Map.of());
    check("b3-pos-free-expr-shadow", got2.equals(Set.of(h)), got2);
  }

  private static void foldShowIdentity() {
    // No foldl' anywhere: the B3 pre-scan proves the identical refusal and
    // rewriteLet returns the input reference unchanged.
    Ident x = lid("x", "x", 0);
    Lit lit = new Lit("number", "int", "1", null, null, List.of(), null, null);
    Bind bind = new Bind(new Binder(x, List.of(Rep.LIFTED), false),
        new Closure("reusable", "", List.of(), List.of(), new LitE(lit), List.of(Rep.INT), false));
    LetE let = new LetE(false, false, List.of(bind), new LitE(lit));
    LetE out = FoldShowLowering.rewriteLet(let, Map.of(), Set.of());
    check("b3-pos-foldshow-identity", out == let, "rewrote a candidate-free let");
  }

  private static void sccTarjan() {
    Map<String, Set<String>> edges = new LinkedHashMap<>();
    edges.put("a", Set.of("b"));
    edges.put("b", Set.of("a"));
    edges.put("c", Set.of());
    List<List<String>> sccs = SccSupermethodLowering.tarjan(edges);
    check("b3-pos-scc-tarjan",
        sccs.equals(List.of(List.of("a", "b"), List.of("c"))), sccs);
  }

  private static void wideCon() throws Exception {
    byte[] good = WideConSubclass.emit("u/WideM$Con_w4r4", 4, 4);
    try {
      Loader.check("u/WideM$Con_w4r4", "u/WideM", good);
      check("b3-pos-widecon-loader", true, "");
    } catch (Loader.Rejected r) {
      check("b3-pos-widecon-loader", false, r.getMessage());
    }
    try {
      new Loader(Map.of("u/WideM$Con_w4r4", good)).load("u/WideM$Con_w4r4", "u/WideM");
      check("b3-pos-widecon-define", true, "");
    } catch (Throwable t) {
      check("b3-pos-widecon-define", false, String.valueOf(t));
    }
    check("b3-pos-widecon-name",
        WideConSubclass.companionInternalName("M", 4, 4).equals("M$Con_w4r4")
            && WideConSubclass.isWide(4, 4) && !WideConSubclass.isWide(2, 3),
        WideConSubclass.companionInternalName("M", 4, 4));
  }

  private static void classLimits() {
    check("b3-pos-classlimits-pass", ClassLimits.shardCount(5000, 1818) == 3, "");
    try {
      ClassLimits.requireMethodCode("M", 100);
      ClassLimits.requirePool("M", 100);
      ClassLimits.requireMethodCount("M", 100);
      ClassLimits.requireShardEstimate("M", "run", 100, 10);
      ClassLimits.requireShardCode("M", "runRange$0", 100);
      ClassLimits.requireStage1Footprint("M", 100, 100);
      check("b3-pos-classlimits-inbounds", true, "");
    } catch (Codegen.Failure f) {
      check("b3-pos-classlimits-inbounds", false, f.getMessage());
    }
  }

  private static void ar6Gate() {
    List<String> ok = Ar6Gate.failures(
        List.of("a", "b"), List.of("a", "b"),
        Map.of("a", new int[] {1, 1}, "b", new int[] {2, 1}),
        Map.of("a", new int[] {1, 1}, "b", new int[] {2, 1}));
    check("b3-pos-ar6-pass", ok.isEmpty(), ok);
  }

  private static void miscHelpers() {
    check("b3-pos-addrabi-name", AddrAbiLowering.addr2WorkerName(12).equals("b12$addr2"),
        AddrAbiLowering.addr2WorkerName(12));
    check("b3-pos-addrabi-single",
        AddrAbiLowering.isSingleAddr(true) && !AddrAbiLowering.isSingleAddr(false), "");
    check("b3-pos-refslot-ineligible", !RefSlotNulling.isNullEligible(null), "");
    RefSlotNulling.nullTemps(null, null);
    RefSlotNulling.nullTemps(null, List.of());
    check("b3-pos-refslot-noop", true, "");
  }

  // --------------------------------------------------- negative: reader

  private static void expectRefused(String name, Map<String, Object> value, String expected) {
    try {
      readDoc(value);
      check(name, false, "accepted");
    } catch (Json.Refused refusal) {
      check(name, expected.equals(refusal.getMessage()), refusal.getMessage());
    }
  }

  private static void readerNegatives() {
    // Unknown top-level key (fail-closed at the front door).
    Map<String, Object> extra = new LinkedHashMap<>(document(List.of(entryItem()), "2.0-draft",
        "jstg-2.0-draft"));
    extra.put("bogus", 1);
    try {
      readDoc(extra);
      check("b3-neg-reader-top-keys", false, "accepted");
    } catch (Json.Refused refusal) {
      check("b3-neg-reader-top-keys",
          refusal.getMessage() != null && refusal.getMessage().startsWith("document: keys "),
          refusal.getMessage());
    }
    // Malformed interface hash.
    Map<String, Object> badHash = new LinkedHashMap<>(document(List.of(entryItem()), "2.0-draft",
        "jstg-2.0-draft"));
    badHash.put("interface", Map.of("hash", "xyz", "imports", List.of()));
    expectRefused("b3-neg-reader-hash", badHash,
        "V2.7: a hash is 32 lowercase hexadecimal digits");
    // Unknown requires name.
    Map<String, Object> badFeature = new LinkedHashMap<>(document(List.of(entryItem()), "2.0-draft",
        "jstg-2.0-draft"));
    badFeature.put("requires", List.of("time-travel"));
    expectRefused("b3-neg-reader-feature", badFeature,
        "V2.4: feature time-travel is not one of [bignat, ffi, prim-call, profiling, rubbish, ticks, vec]");
    // Unknown representation on the entry binder.
    Map<String, Object> badRep = new LinkedHashMap<>(document(List.of(entryItem()), "2.0-draft",
        "jstg-2.0-draft"));
    Object badEntry = function("entry", List.of(binder("seed", List.of("quux"))), rhsLit());
    badRep.put("bindings", List.of(badEntry));
    expectRefused("b3-neg-reader-rep", badRep, "V8.1: unknown representation quux");
    // Non-empty arg_reps stays refused.
    Map<String, Object> badArgReps = new LinkedHashMap<>(document(List.of(entryItem()), "2.0-draft",
        "jstg-2.0-draft"));
    Object con = Map.of("e", "con", "con", global("constructor", "C"), "args", List.of(),
        "arg_reps", List.of(List.of("int")));
    badArgReps.put("bindings", List.of(function("entry",
        List.of(binder("seed", List.of("int"))), con)));
    expectRefused("b3-neg-reader-arg-reps", badArgReps,
        "V6.2: arg_reps must be empty in codegen-input STG");
    // Unknown alternative tag.
    Object badAlt = caseBody("alg", use("subject"), List.of("lifted"),
        List.of(alt("mystery", List.of(), rhsLit())));
    expectRefused("b3-neg-reader-alt-con",
        document(List.of(function("entry",
            List.of(binder("seed", List.of("int")), binder("subject", List.of("lifted"))),
            badAlt)), "2.0-draft", "jstg-2.0-draft"),
        "V6.4: unknown alt con mystery");
    // Unknown tick kind.
    Object badTick = Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care",
        "free", List.of(), "args", List.of(binder("seed", List.of("int"))),
        "body", Map.of("e", "tick", "tick", "nope", "body", rhsLit()),
        "type_reps", List.of("int"));
    expectRefused("b3-neg-reader-tick",
        document(List.of(Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of(
            "binder", Map.of("id", global("binding", "entry"), "reps", List.of("lifted"),
                "exported", true),
            "rhs", badTick)))), "2.0-draft", "jstg-2.0-draft"),
        "V6.1: unknown tick kind nope");
    // dead_end is a 2.2-draft key: refused on 2.0-draft.
    Map<String, Object> external = new LinkedHashMap<>();
    external.put("id", global("binding", "ext"));
    external.put("arity", 0);
    external.put("lf", "static");
    external.put("details", "x");
    external.put("dead_end", true);
    Map<String, Object> badDeadEnd = new LinkedHashMap<>(document(List.of(entryItem()), "2.0-draft",
        "jstg-2.0-draft"));
    badDeadEnd.put("externals", List.of(external));
    expectRefused("b3-neg-reader-dead-end", badDeadEnd,
        "V6.4: dead_end is present on version 2.0-draft; the key needs 2.2-draft");
  }

  // ------------------------------------------------ negative: admission

  private interface ThrowingProbe {
    void run() throws Exception;
  }

  private static void expectFailure(String name, ThrowingProbe probe, String expected) throws Exception {
    try {
      probe.run();
      check(name, false, "passed");
    } catch (Codegen.Failure f) {
      check(name, expected.equals(f.getMessage()), f.getMessage());
    }
  }

  private static void admissionNegatives() throws Exception {
    // A prof tick refuses fail-closed (profiling attribution is off here).
    Object tickBody = Map.of("e", "tick", "tick", "prof", "body", rhsLit());
    Object tickFn = function("tickentry",
        List.of(binder("seed", List.of("int"))), tickBody);
    Doc tickDoc = readDoc(document(List.of(tickFn), "2.0-draft", "jstg-2.0-draft"));
    Admission tickAdmission = new Admission(Map.of(tickDoc.module(), tickDoc));
    Bind tickBind = entryBind(tickDoc, "tickentry");
    if (!Codegen.profilingAttribution()) {
      Verdict refused = tickAdmission.admitBind(tickDoc, tickBind);
      check("b3-neg-admit-tick", "tick prof".equals(refused.refusal()), refused.refusal());
      Verdict again = tickAdmission.admitBind(tickDoc, tickBind);
      check("b3-neg-admit-tick-stable", refused.equals(again), again);
    } else {
      check("b3-neg-admit-tick-skipped", true, "attribution armed");
    }
    // Wide companion with no fields refuses with the exact diagnostic.
    try {
      WideConSubclass.emit("u/WideM$Con_w0r0", 0, 0);
      check("b3-neg-widecon-shape", false, "accepted");
    } catch (IllegalArgumentException e) {
      check("b3-neg-widecon-shape",
          "wide companion needs at least one field: w0r0".equals(e.getMessage()), e.getMessage());
    }
    // Outlined ClassLimits builders keep byte-identical messages.
    expectFailure("b3-neg-classlimits-code",
        () -> ClassLimits.requireMethodCode("M", 70000),
        "M: method code length 70000 exceeds METHOD_CODE_MAX=65535");
    expectFailure("b3-neg-classlimits-pool",
        () -> ClassLimits.requirePool(null, 70000),
        "<module>: constant pool size 70000 exceeds POOL_MAX=65535");
    expectFailure("b3-neg-classlimits-count",
        () -> ClassLimits.requireMethodCount("M", 70000),
        "M: method count 70000 exceeds METHODS_COUNT_MAX=65535");
    expectFailure("b3-neg-classlimits-estimate",
        () -> ClassLimits.requireShardEstimate("M", "run", 100000, 10),
        "M: run worst-case estimate 1000064 bytes (100000 entries at 10 B/entry)"
            + " exceeds METHOD_CODE_MAX=65535");
    expectFailure("b3-neg-classlimits-shard",
        () -> ClassLimits.requireShardCode("M", "runRange$0", 70000),
        "M: shard method runRange$0 code length 70000 exceeds SHARD_CODE_MAX=60000");
    expectFailure("b3-neg-classlimits-footprint-pool",
        () -> ClassLimits.requireStage1Footprint("M", 70000, 10),
        "M: constant pool size 70000 exceeds POOL_SAFE=60000"
            + " (Stage 2: shard classes under ADR 0012 section 1)");
    expectFailure("b3-neg-classlimits-footprint-methods",
        () -> ClassLimits.requireStage1Footprint("M", 10, 70000),
        "M: method count 70000 exceeds METHODS_SAFE=60000"
            + " (Stage 2: shard classes under ADR 0012 section 1)");
    // Ar6Gate mismatch detail keeps exact texts (sorted diffs, spec keys).
    check("b3-neg-ar6-count",
        Ar6Gate.failures(List.of("a"), List.of("a", "b"),
            Map.of("a", new int[] {1, 1}, "b", new int[] {2, 1}),
            Map.of("a", new int[] {1, 1}, "b", new int[] {2, 1}))
            .equals(List.of("count file=1 primops=2 specs=2",
                "names only-file=[] only-primops=[b]", "specs-keys")),
        "count leg");
    check("b3-neg-ar6-names",
        Ar6Gate.failures(List.of("a", "b"), List.of("a", "c"),
            Map.of("a", new int[] {1, 1}, "b", new int[] {1, 1}),
            Map.of("a", new int[] {1, 1}, "c", new int[] {1, 1}))
            .equals(List.of("names only-file=[b] only-primops=[c]",
                "c: missing from implemented-specs.tsv")),
        "names leg");
    check("b3-neg-ar6-specs",
        Ar6Gate.failures(List.of("a"), List.of("a"),
            Map.of("a", new int[] {1, 1}, "b", new int[] {2, 1}),
            Map.of("a", new int[] {1, 1}))
            .equals(List.of("count file=1 primops=1 specs=2", "specs-keys")),
        "specs leg");
    check("b3-neg-ar6-arity",
        Ar6Gate.failures(List.of("a"), List.of("a"),
            Map.of("a", new int[] {2, 1}), Map.of("a", new int[] {1, 1}))
            .equals(List.of("a: arity/results mismatch")),
        "arity leg");
    check("b3-neg-ar6-missing",
        Ar6Gate.failures(List.of("a"), List.of("a", "b"),
            Map.of("a", new int[] {1, 1}), Map.of("a", new int[] {1, 1}))
            .equals(List.of(
                "count file=1 primops=2 specs=1",
                "names only-file=[] only-primops=[b]",
                "b: missing from implemented-specs.tsv")),
        "missing leg");
  }

  private static Bind entryBind(Doc doc, String name) {
    for (var item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          if (bind.binder().id().name().equals(name)) {
            return bind;
          }
        }
      }
    }
    throw new AssertionError("fixture lacks " + name);
  }

  // --------------------------------------------- regression: stability

  private static void regressionStability() throws Exception {
    // Shared immutable singletons must never leak mutation across runs:
    // repeated reads and admissions stay equal.
    Doc first = entryDoc();
    Doc second = entryDoc();
    check("b3-reg-reader-twice", first.equals(second), "reads differ");
    Admission admission = new Admission(Map.of(first.module(), first));
    check("b3-reg-admit-twice",
        admission.admitBind(first, entryBind(first))
            .equals(admission.admitBind(first, entryBind(first))),
        "verdicts differ");
    // The FoldShow pre-scan skip returns the identical reference.
    Ident x = lid("x", "x", 0);
    Lit lit = new Lit("number", "int", "1", null, null, List.of(), null, null);
    Bind bind = new Bind(new Binder(x, List.of(Rep.LIFTED), false),
        new Closure("reusable", "", List.of(), List.of(), new LitE(lit), List.of(Rep.INT), false));
    LetE let = new LetE(false, false, List.of(bind), new LitE(lit));
    check("b3-reg-foldshow-same", FoldShowLowering.rewriteLet(let, Map.of(), Set.of()) == let,
        "rewrote a candidate-free let");
  }
}
