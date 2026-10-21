// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * D-038 boxed physical-layout controls using existing Reader/Admission/Codegen.
 *
 * <p>Ordinary fixtures pass through the real JSON Reader, with a real formal
 * on every function. Count mutants retain identical field metadata; pattern
 * mutants retain identical constructor/count while changing only binder reps.
 * No check relates field count to rep_arity. Empty metadata on tuple descriptors
 * is intentional, not a boxed-layout error. Missing boxed metadata and internal
 * VOID controls are explicitly direct-Reader/direct-model defensive cases,
 * not claims that those documents satisfy the protected schema.
 *
 * <p>Backstop probes deliberately supply admitted verdicts through the existing
 * package Codegen constructor, so Admission cannot mask unsafe indexing/stores.
 * The unknown-external probe instead uses its real Admission verdict. A typed
 * Codegen.Failure is required: an unchecked exception or verifier rejection
 * cannot count as the requested refusal. Positive emission uses the actual
 * checked Loader, with no class initialization or Haskell execution.
 *
 * <p>Source-only delivery: compilation, parent RED/corrected GREEN, bytecode
 * verification and all native/JVM execution are UNRUN. No production test hooks,
 * filesystem scratch, subprocesses, or new dependencies are needed by this check.
 */
public final class ConstructorLayoutAdmissionCheck {
  private ConstructorLayoutAdmissionCheck() {}

  private static final String MODULE = "ConstructorLayout";
  private static int checks;

  public static void main(String[] args) throws Exception {
    // Parent prediction: the first real-formal, zero-actual ConE is admitted.
    // This is not an executed RED; all controls remain required after repair.
    argumentCounts();
    positives();
    argumentBanksAndWidths();
    patternLayouts();
    defensiveMetadata();
    emitterBackstops();
    System.out.println("ConstructorLayoutAdmissionCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean condition, Object detail) {
    if (!condition) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
    System.out.println("PASS constructor layout: " + name);
  }

  private record Fixture(Doc doc, Bind entry, Admission admission) {}

  private static Fixture fixture(Map<String, Object> value) throws Exception {
    Doc doc = Reader.read(Json.render(value).getBytes(StandardCharsets.UTF_8));
    return fixture(doc);
  }

  private static Fixture fixture(Doc doc) {
    Bind entry = null;
    for (var item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          if (bind.binder().id().name().equals("entry")) {
            entry = bind;
          }
        }
      }
    }
    if (entry == null) {
      throw new AssertionError("fixture has no entry binding");
    }
    return new Fixture(doc, entry, new Admission(Map.of(doc.module(), doc)));
  }

  private static Verdict verdict(Fixture fixture) {
    return fixture.admission().admitBind(fixture.doc(), fixture.entry());
  }

  private static void refused(String name, Fixture fixture) {
    Verdict verdict = verdict(fixture);
    check(name + " refuses entry", verdict.refusal() != null
        && !verdict.refusal().isBlank() && verdict.id().equals(fixture.entry().binder().id()), verdict);
  }

  /** Real positive verdicts, checked class bytes, and original manifest kind. */
  private static void emits(String name, Fixture fixture) throws Exception {
    Verdict verdict = verdict(fixture);
    check(name + " admits", verdict.refusal() == null, verdict.refusal());
    Codegen codegen = new Codegen(fixture.admission(), fixture.doc(),
        Map.of(verdict.id().key(), verdict));
    byte[] bytes = codegen.compile();
    String internalName = Codegen.classNameOf(fixture.doc().unit(), fixture.doc().module());
    new Loader(Map.of(internalName, bytes)).verify(internalName, internalName);
    Map<String, Object> manifest = Json.obj(Json.parse(
        codegen.manifest(List.of(verdict)).getBytes(StandardCharsets.UTF_8)), "manifest");
    List<Object> bindings = Json.arr(manifest.get("bindings"), "bindings");
    Map<String, Object> row = Json.obj(bindings.getFirst(), "binding");
    String kind = fixture.entry().rhs() instanceof Closure ? "function" : "static";
    check(name + " emits verified " + kind,
        kind.equals(row.get("kind")) && bytes.length > 8, row);
  }

  private static void codegenRefuses(String name, Fixture fixture, boolean bypassAdmission)
      throws Exception {
    Verdict real = verdict(fixture);
    if (!bypassAdmission) {
      check(name + " remains unknown to Admission", real.refusal() == null, real.refusal());
    }
    Verdict input = bypassAdmission
        ? new Verdict(real.id(), null, Set.copyOf(real.refs())) : real;
    Codegen codegen = new Codegen(fixture.admission(), fixture.doc(), Map.of(input.id().key(), input));
    try {
      codegen.compile();
    } catch (Codegen.Failure refusal) {
      check(name + " gives owned typed Codegen.Failure",
          fixture.entry().binder().id().equals(refusal.owner())
              && refusal.getMessage() != null && !refusal.getMessage().isBlank(), refusal);
      return;
    }
    throw new AssertionError(name + ": Codegen emitted a malformed boxed layout");
  }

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

  private static Map<String, Object> var(String name) { return Map.of("var", local(name)); }
  private static Map<String, Object> use(String name) {
    return Map.of("e", "app", "fun", local(name), "args", List.of());
  }
  private static Map<String, Object> number(long value) {
    return Map.of("lit", Map.of("l", "number", "type", "int", "value", Long.toString(value)));
  }
  private static Map<String, Object> nullAddr() {
    return Map.of("lit", Map.of("l", "null-addr"));
  }
  private static Map<String, Object> con(List<?> args) {
    return Map.of("e", "con", "con", global("constructor", "C"),
        "arg_reps", List.of(), "args", args);
  }
  private static Map<String, Object> conRhs(List<?> args) {
    return Map.of("kind", "con", "ccs", "dont-care", "con", global("constructor", "C"),
        "args", args);
  }
  private static Map<String, Object> function(List<?> args, Object body, List<String> results) {
    return Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care",
        "free", List.of(), "args", args, "body", body, "type_reps", results);
  }
  private static Map<String, Object> top(Object rhs) {
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of(
        "binder", Map.of("id", global("binding", "entry"), "reps", List.of("lifted"),
            "exported", true), "rhs", rhs)));
  }
  private static Map<String, Object> constructor(List<String> fields, int arity) {
    Map<String, Object> row = new LinkedHashMap<>();
    row.put("id", global("constructor", "C"));
    row.put("tycon", global("tycon", "T"));
    row.put("tag", 1);
    row.put("rep_arity", arity);
    if (fields != null) {
      row.put("field_reps", fields);
    }
    return row;
  }

  private static Map<String, Object> document(
      Object rhs, List<Map<String, Object>> constructors, List<?> externals, List<String> requires) {
    List<Object> siblings = new ArrayList<>();
    for (Map<String, Object> row : constructors) {
      siblings.add(Map.of("id", row.get("id"), "tag", row.get("tag")));
    }
    return Map.ofEntries(
        Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", MODULE)),
        Map.entry("producer", Map.of("ghc", "hand-shaped-fixture", "frontend", "constructor-layout-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()), Map.entry("requires", requires),
        Map.entry("bindings", List.of(top(rhs))), Map.entry("constructors", constructors),
        Map.entry("tycons", List.of(Map.of("id", global("tycon", "T"), "constructors", siblings))),
        Map.entry("externals", externals));
  }

  private enum Site { EXPRESSION, TOP_RHS, LOCAL_RHS }

  private static Fixture application(Site site, List<String> fields, List<?> args, int arity)
      throws Exception {
    return application(site, fields, args, arity, List.of());
  }

  private static Fixture application(Site site, List<String> fields, List<?> args, int arity,
      List<String> requires) throws Exception {
    Object rhs = switch (site) {
      case TOP_RHS -> conRhs(args);
      case EXPRESSION -> function(List.of(binder("seed", List.of("int"))), con(args), List.of("lifted"));
      case LOCAL_RHS -> function(List.of(binder("seed", List.of("int"))),
          Map.of("e", "let", "rec", false, "binds", List.of(Map.of(
              "binder", binder("box", List.of("lifted")), "rhs", conRhs(args))),
              "body", use("box")), List.of("lifted"));
    };
    return fixture(document(rhs, List.of(constructor(fields, arity)), List.of(), requires));
  }

  private static Fixture localActual(List<String> fields, List<String> actual) throws Exception {
    return fixture(document(function(List.of(binder("seed", List.of("int")), binder("actual", actual)),
        con(List.of(var("actual"))), List.of("lifted")),
        List.of(constructor(fields, 1)), List.of(),
        actual.stream().anyMatch(rep -> rep.startsWith("vec:")) ? List.of("vec") : List.of()));
  }

  private static Fixture alternative(List<String> fields, List<List<String>> binderReps)
      throws Exception {
    List<Object> binders = new ArrayList<>();
    for (int i = 0; i < binderReps.size(); i++) {
      binders.add(binder("field" + i, binderReps.get(i)));
    }
    Object body = Map.of("e", "case", "scrut", use("subject"),
        "binder", binder("scrut", List.of("lifted")),
        "alt_type", Map.of("t", "alg", "tycon", global("tycon", "T")),
        "alts", List.of(Map.of("con", Map.of("c", "data", "con", global("constructor", "C")),
            "binders", binders, "rhs", use("seed"))));
    return fixture(document(function(List.of(binder("seed", List.of("int")),
        binder("subject", List.of("lifted"))), body, List.of("int")),
        List.of(constructor(fields, fields.size())), List.of(), List.of()));
  }

  private static Fixture unknownExternal(String field) throws Exception {
    Map<String, Object> leafConstructor = Map.of("entity", "constructor", "unit", "library",
        "module", "ExternalConstructors", "ns", "d", "name", "Leaf");
    Map<String, Object> leafWorker = Map.of("entity", "binding", "unit", "library",
        "module", "ExternalConstructors", "ns", "v", "name", "Leaf");
    Map<String, Object> leafType = Map.of("entity", "tycon", "unit", "library",
        "module", "ExternalConstructors", "ns", "t", "name", "LeafType");
    Map<String, Object> leaf = new LinkedHashMap<>(constructor(List.of(), 0));
    leaf.put("id", leafConstructor);
    leaf.put("tycon", leafType);
    Object rhs = function(List.of(binder("seed", List.of("int"))),
        con(List.of(Map.of("var", leafWorker))), List.of("lifted"));
    Map<String, Object> external = Map.of("id", leafWorker,
        "arity", 0, "lf", "constructor", "details", "con-worker"); // reps deliberately absent
    Map<String, Object> value = new LinkedHashMap<>(document(rhs,
        List.of(constructor(List.of(field), 1), leaf), List.of(external), List.of()));
    value.put("tycons", List.of(
        Map.of("id", global("tycon", "T"), "constructors", List.of(
            Map.of("id", global("constructor", "C"), "tag", 1))),
        Map.of("id", leafType, "constructors", List.of(Map.of("id", leafConstructor, "tag", 1)))));
    Fixture fixture = fixture(value);
    check("unknown external really has null reps",
        fixture.doc().externals().values().iterator().next().reps() == null, "Reader invented reps");
    return fixture;
  }

  private static void positives() throws Exception {
    for (Site site : Site.values()) {
      emits(site + " boxed nullary", application(site, List.of(), List.of(), 0));
      emits(site + " exact physical count, unequal rep_arity",
          application(site, List.of("int", "word"), List.of(number(7), number(11)), 1));
      emits(site + " Addr REF carrier", application(site, List.of("addr"), List.of(nullAddr()), 1));
    }
    emits("same WORD bank, different scalar spelling", localActual(List.of("double"), List.of("word")));
    emits("same REF bank, different boxed spelling", localActual(List.of("boxed"), List.of("unlifted")));
    emits("dynamic VEC REF carrier", localActual(List.of("vec:16:int8"), List.of("vec:16:int8")));
    emits("dynamic mixed WORD/REF allocation", fixture(document(
        function(List.of(binder("seed", List.of("int")), binder("object", List.of("lifted"))),
            con(List.of(number(31), nullAddr(), var("object"))), List.of("lifted")),
        List.of(constructor(List.of("int", "addr", "lifted"), 2)), List.of(), List.of())));
    emits("mixed WORD/REF pattern", alternative(List.of("int", "lifted", "addr"),
        List.of(List.of("word"), List.of("boxed"), List.of("addr"))));
    emits("unknown external REF carrier", unknownExternal("lifted"));

    Map<String, Object> rubbish = Map.of("lit", Map.of("l", "rubbish", "reps", List.of("word8")));
    for (Site site : Site.values()) {
      emits(site + " admitted word rubbish",
          application(site, List.of("word"), List.of(rubbish), 1, List.of("rubbish")));
    }

    Map<String, Object> tuple = new LinkedHashMap<>(constructor(null, 2));
    tuple.put("unboxed", "tuple");
    Fixture tupleValues = fixture(document(function(List.of(binder("seed", List.of("int"))),
        con(List.of(number(17), number(23))), List.of("int", "int")), List.of(tuple), List.of(), List.of()));
    emits("tuple has no boxed field metadata", tupleValues);
    Map<String, Object> unit = new LinkedHashMap<>(tuple);
    unit.put("rep_arity", 0);
    Fixture tupleUnit = fixture(document(function(List.of(binder("seed", List.of("int"))),
        con(List.of()), List.of()), List.of(unit), List.of(), List.of()));
    emits("empty tuple keeps zero-result ABI", tupleUnit);
    Object tupleCase = Map.of("e", "case", "scrut", con(List.of(number(17), number(23))),
        "binder", binder("tuple", List.of("int", "int")),
        "alt_type", Map.of("t", "multi", "arity", 2),
        "alts", List.of(Map.of("con", Map.of("c", "data", "con", global("constructor", "C")),
            "binders", List.of(binder("first", List.of("int")), binder("second", List.of("int"))),
            "rhs", use("first"))));
    emits("tuple pattern keeps multi-value ABI", fixture(document(
        function(List.of(binder("seed", List.of("int"))), tupleCase, List.of("int")),
        List.of(tuple), List.of(), List.of())));
  }

  private static void argumentCounts() throws Exception {
    for (Site site : Site.values()) {
      for (int count : new int[] {0, 1, 3}) {
        List<Object> args = new ArrayList<>();
        for (int i = 0; i < count; i++) {
          args.add(number(i + 1));
        }
        refused(site + " two fields / " + count + " actuals",
            application(site, List.of("int", "int"), args, 2));
      }
      refused(site + " nullary descriptor with an actual",
          application(site, List.of(), List.of(number(1)), 0));
    }
  }

  private static void argumentBanksAndWidths() throws Exception {
    for (Site site : Site.values()) {
      refused(site + " WORD actual into REF field",
          application(site, List.of("lifted"), List.of(number(1)), 1));
      refused(site + " REF actual into WORD field",
          application(site, List.of("int"), List.of(nullAddr()), 1));
    }
    refused("zero-width constructor actual", localActual(List.of("int"), List.of()));
    refused("multi-rep constructor actual", localActual(List.of("int"), List.of("int", "int")));
    refused("VEC REF actual into WORD field", localActual(List.of("int"), List.of("vec:16:int8")));
  }

  private static void patternLayouts() throws Exception {
    for (int count : new int[] {0, 1, 3}) {
      List<List<String>> binders = new ArrayList<>();
      for (int i = 0; i < count; i++) {
        binders.add(List.of("int"));
      }
      refused("two fields / " + count + " pattern binders", alternative(List.of("int", "int"), binders));
    }
    refused("zero-width pattern binder", alternative(List.of("int"), List.of(List.of())));
    refused("multi-rep pattern binder", alternative(List.of("int"), List.of(List.of("int", "int"))));
    refused("REF pattern binder for WORD field", alternative(List.of("int"), List.of(List.of("lifted"))));
    refused("WORD pattern binder for REF field", alternative(List.of("lifted"), List.of(List.of("int"))));
  }

  private static Doc replaceEntry(Fixture fixture, Bind entry, Map<String, Constructor> constructors) {
    Doc d = fixture.doc();
    return new Doc(d.unit(), d.module(), d.requires(), List.of(new BindGroup(false, List.of(entry))),
        constructors, d.tycons(), d.externals(), d.iface());
  }

  private static void defensiveMetadata() throws Exception {
    // This bypasses schema validation, just like a direct Reader caller.
    Fixture missing = application(Site.EXPRESSION, null, List.of(), 0);
    check("missing fields is a direct-Reader case",
        missing.doc().constructors().values().iterator().next().fieldReps() == null, "unexpected layout");
    refused("missing boxed field metadata", missing);

    Fixture valid = application(Site.EXPRESSION, List.of("int"), List.of(number(1)), 1);
    Constructor original = valid.doc().constructors().values().iterator().next();
    Constructor invalid = new Constructor(original.id(), original.tycon(), original.tag(), original.repArity(),
        List.of(Rep.VOID), null);
    refused("internal VOID field is not physical storage", fixture(replaceEntry(valid, valid.entry(),
        Map.of(invalid.id().key(), invalid))));

    Fixture formal = localActual(List.of("int"), List.of("int"));
    Closure function = (Closure) formal.entry().rhs();
    List<Binder> args = new ArrayList<>(function.args());
    args.set(1, new Binder(args.get(1).id(), List.of(Rep.VOID), false));
    Bind voidActual = new Bind(formal.entry().binder(), new Closure(function.update(), function.ccs(),
        function.free(), List.copyOf(args), function.body(), function.typeReps(), function.deadEnd()));
    refused("internal VOID constructor actual",
        fixture(replaceEntry(formal, voidActual, formal.doc().constructors())));

    Fixture pattern = alternative(List.of("int"), List.of(List.of("int")));
    Closure closure = (Closure) pattern.entry().rhs();
    CaseE old = (CaseE) closure.body();
    Alt alt = old.alts().getFirst();
    Binder oldBinder = alt.binders().getFirst();
    Alt voidAlt = new Alt(alt.c(), alt.con(), alt.lit(),
        List.of(new Binder(oldBinder.id(), List.of(Rep.VOID), false)), alt.rhs());
    CaseE changed = new CaseE(old.scrut(), old.binder(), old.altType(), List.of(voidAlt));
    Bind changedEntry = new Bind(pattern.entry().binder(), new Closure(closure.update(), closure.ccs(),
        closure.free(), closure.args(), changed, closure.typeReps(), closure.deadEnd()));
    refused("internal VOID pattern binder", fixture(replaceEntry(pattern, changedEntry, pattern.doc().constructors())));

    Map<String, Object> sum = new LinkedHashMap<>(constructor(null, 1));
    sum.put("unboxed", "sum");
    refused("unboxed sum remains unsupported", fixture(document(function(List.of(binder("seed", List.of("int"))),
        con(List.of(number(1))), List.of("lifted")), List.of(sum), List.of(), List.of())));
  }

  private static void emitterBackstops() throws Exception {
    codegenRefuses("bypassed zero-actual count", application(Site.EXPRESSION,
        List.of("int"), List.of(), 1), true);
    codegenRefuses("bypassed excess-actual count", application(Site.EXPRESSION,
        List.of("int"), List.of(number(1), number(2)), 1), true);
    codegenRefuses("bypassed actual bank", localActual(List.of("int"), List.of("lifted")), true);
    codegenRefuses("bypassed pattern count", alternative(List.of("int"),
        List.of(List.of("int"), List.of("int"))), true);
    codegenRefuses("bypassed pattern bank", alternative(List.of("int"), List.of(List.of("lifted"))), true);
    codegenRefuses("unknown external actual has emitted REF bank", unknownExternal("int"), false);
  }
}
