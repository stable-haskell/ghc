// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * D-018 consumer dispatch guards through real Reader/Admission and Codegen.
 *
 * <p>Each function has a real formal; malformed arms retain the same scrutinee,
 * binder, constructor table and RHS as their positive twins. Both a lone arm
 * and an arm beside DEFAULT are checked: merely ignoring an arm is not refusal.
 * Unknown alternative kinds are deliberately direct-Reader defensive inputs,
 * not claims of schema validity: the Reader refuses them with its V6.4
 * diagnostic before Admission ever sees them, while known-but-misplaced
 * kinds still reach Admission's typed dispatch refusal and the emitter
 * backstop below. No protected validator or producer is changed.
 *
 * <p>The separately labelled emitter backstops force an admitted Verdict using
 * the existing package API. Only the exact owned Codegen.Failure counts; null
 * dereferences, generic emission errors and verifier errors cannot pass. Positive
 * emission uses the real checked Loader without initializing or running classes.
 * Multi data/default, void tuples, vector DEFAULT and 2.2 empty-alts semantics
 * remain controls, without adding a multi cardinality or representation policy.
 *
 * <p>Source-only: all compilation, Reader/Admission calls, bytecode verification,
 * parent RED/corrected GREEN and native/JVM execution remain UNRUN.
 */
public final class CaseAlternativeAdmissionCheck {
  private CaseAlternativeAdmissionCheck() {}

  private static final String MODULE = "CaseAlternative";
  private static int checks;
  private record Fixture(Doc doc, Bind entry, Admission admission) {}

  public static void main(String[] args) throws Exception {
    malformedDispatch();
    positiveDispatch();
    existingSpecialCases();
    defaultOnlyAlgSkipsConCheckcast();
    System.out.println("CaseAlternativeAdmissionCheck: " + checks + " checks passed");
  }

  private static void check(String label, boolean condition, Object detail) {
    if (!condition) throw new AssertionError(label + ": " + detail);
    checks++;
    System.out.println("PASS case alternative: " + label);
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

  private static Map<String, Object> use(String name) {
    return Map.of("e", "app", "fun", local(name), "args", List.of());
  }

  private static Map<String, Object> number(int value) {
    return Map.of("l", "number", "type", "int", "value", Integer.toString(value));
  }

  private static Object rhs() { return Map.of("e", "lit", "lit", number(17)); }

  private static Object con(List<Object> args) {
    return Map.of("e", "con", "con", global("constructor", "C"),
        "args", args, "arg_reps", List.of());
  }

  private static Object alt(String kind, List<Object> binders, Object body) {
    Object head = switch (kind) {
      case "data" -> Map.of("c", kind, "con", global("constructor", "C"));
      case "lit" -> Map.of("c", kind, "lit", number(0));
      default -> Map.of("c", kind);
    };
    return Map.of("con", head, "binders", binders, "rhs", body);
  }

  private static Object altType(String type, int arity, String rep) {
    return switch (type) {
      case "alg" -> Map.of("t", type, "tycon", global("tycon", "T"));
      case "prim" -> Map.of("t", type, "rep", rep);
      case "multi" -> Map.of("t", type, "arity", arity);
      default -> Map.of("t", type);
    };
  }

  private static Object caseBody(String type, Object scrut, List<String> reps,
      int arity, String rep, List<Object> alts) {
    return Map.of("e", "case", "scrut", scrut, "binder", binder("caseValue", reps),
        "alt_type", altType(type, arity, rep), "alts", alts);
  }

  private static Object function(String name, List<Object> args, Object body, boolean deadEnd) {
    Map<String, Object> closure = new LinkedHashMap<>();
    closure.put("kind", "closure");
    closure.put("update", "reentrant");
    closure.put("ccs", "dont-care");
    closure.put("free", List.of());
    closure.put("args", args);
    closure.put("body", body);
    closure.put("type_reps", List.of("int"));
    if (deadEnd) closure.put("dead_end", true);
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of(
        "binder", Map.of("id", global("binding", name), "reps", List.of("lifted"),
            "exported", true), "rhs", closure)));
  }

  private static Map<String, Object> document(List<Object> bindings, boolean tuple, int arity) {
    Map<String, Object> ctor = new LinkedHashMap<>();
    ctor.put("id", global("constructor", "C"));
    ctor.put("tycon", global("tycon", "T"));
    ctor.put("tag", 1);
    ctor.put("rep_arity", arity);
    if (tuple) ctor.put("unboxed", "tuple");
    else ctor.put("field_reps", List.of());
    return new LinkedHashMap<>(Map.ofEntries(
        Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", MODULE)),
        Map.entry("producer", Map.of("ghc", "hand-shaped-fixture", "frontend", "case-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()), Map.entry("requires", List.of()),
        Map.entry("bindings", bindings), Map.entry("constructors", List.of(ctor)),
        Map.entry("tycons", List.of(Map.of("id", global("tycon", "T"), "constructors",
            List.of(Map.of("id", global("constructor", "C"), "tag", 1))))),
        Map.entry("externals", List.of())));
  }

  /** Copy of the fixture profile with {@code jstg_abi} set, so V2.6 matches {@code version}. */
  @SuppressWarnings("unchecked")
  private static Map<String, Object> withJstgAbi(Map<String, Object> value, String abi) {
    Map<String, Object> profile = new LinkedHashMap<>((Map<String, Object>) value.get("profile"));
    profile.put("jstg_abi", abi);
    return profile;
  }

  private static Fixture read(Map<String, Object> value) throws Json.Refused {
    Doc doc = Reader.read(Json.render(value).getBytes(StandardCharsets.UTF_8));
    Bind entry = null;
    for (var item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          if (bind.binder().id().name().equals("entry")) entry = bind;
        }
      }
    }
    if (entry == null) throw new AssertionError("fixture lacks entry");
    return new Fixture(doc, entry, new Admission(Map.of(doc.module(), doc)));
  }

  private static Map<String, Object> ordinaryValue(String type, String kind, boolean besideDefault) {
    boolean multi = type.equals("multi");
    boolean word = type.equals("prim");
    List<Object> alts = new ArrayList<>();
    if (besideDefault) alts.add(alt("default", List.of(), rhs()));
    alts.add(alt(kind, List.of(), rhs()));
    Object body = caseBody(type, multi ? con(List.of()) : use("subject"),
        multi ? List.of() : List.of(word ? "int" : "lifted"), 0, "int", alts);
    return document(List.of(function("entry", List.of(binder("seed", List.of("int")),
        binder("subject", List.of(word ? "int" : "lifted"))), body, false)), multi, 0);
  }

  private static Fixture ordinary(String type, String kind, boolean besideDefault) throws Json.Refused {
    return read(ordinaryValue(type, kind, besideDefault));
  }

  /**
   * Unknown alternative kinds refuse in the Reader with the V6.4
   * diagnostic (fail-closed at the front door); they never reach
   * Admission or the emitter. The exact diagnostic is pinned, like the
   * Admission refusals below.
   */
  private static void readerRefuses(String label, String type, String kind, boolean besideDefault) {
    Map<String, Object> value = ordinaryValue(type, kind, besideDefault);
    try {
      Reader.read(Json.render(value).getBytes(StandardCharsets.UTF_8));
    } catch (Json.Refused refusal) {
      check(label + " direct-Reader typed refusal",
          ("V6.4: unknown alt con " + kind).equals(refusal.getMessage()), refusal.getMessage());
      return;
    }
    throw new AssertionError(label + ": unknown alternative kind was accepted");
  }

  private static String diagnostic(String type, String kind) {
    return "case " + type + " cannot dispatch alternative " + kind;
  }

  private static void refused(String label, Fixture fixture, String expected) {
    Verdict verdict = fixture.admission().admitBind(fixture.doc(), fixture.entry());
    check(label + " real Admission typed refusal", expected.equals(verdict.refusal())
        && verdict.id().equals(fixture.entry().binder().id()), verdict);
  }

  /** Forced verdict is intentional: Admission must not hide the emitter backstop. */
  private static void emitterRefuses(String label, Fixture fixture, String expected) throws Exception {
    Verdict real = fixture.admission().admitBind(fixture.doc(), fixture.entry());
    Verdict forced = new Verdict(real.id(), null, Set.copyOf(real.refs()));
    Codegen codegen = new Codegen(fixture.admission(), fixture.doc(), Map.of(forced.id().key(), forced));
    try {
      codegen.compile();
    } catch (Codegen.Failure failure) {
      check(label + " forced-verdict owned Codegen.Failure", expected.equals(failure.getMessage())
          && fixture.entry().binder().id().equals(failure.owner()), failure);
      return;
    }
    throw new AssertionError(label + ": emitter accepted malformed case dispatch");
  }

  private static void malformedDispatch() throws Exception {
    List<List<String>> bad = new ArrayList<>(List.of(List.of("poly", "data"), List.of("poly", "lit"),
        List.of("prim", "data"), List.of("alg", "lit"), List.of("multi", "lit")));
    for (String type : List.of("poly", "prim", "alg", "multi")) {
      for (String unknown : List.of("mystery", "DEFAULT")) bad.add(List.of(type, unknown));
    }
    for (List<String> pair : bad) {
      for (boolean besideDefault : new boolean[] {false, true}) {
        String type = pair.get(0), kind = pair.get(1);
        String label = type + "/" + kind + (besideDefault ? " beside DEFAULT" : " alone");
        if (kind.equals("mystery") || kind.equals("DEFAULT")) {
          readerRefuses(label, type, kind, besideDefault);
          continue;
        }
        Fixture fixture = ordinary(type, kind, besideDefault);
        refused(label, fixture, diagnostic(type, kind));
        emitterRefuses(label, fixture, diagnostic(type, kind));
      }
    }
  }

  private static void emits(String label, Fixture fixture) throws Exception {
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (var item : fixture.doc().bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          Verdict verdict = fixture.admission().admitBind(fixture.doc(), bind);
          check(label + " admits " + bind.binder().id().name(), verdict.refusal() == null, verdict.refusal());
          verdicts.put(verdict.id().key(), verdict);
        }
      }
    }
    Codegen codegen = new Codegen(fixture.admission(), fixture.doc(), verdicts);
    byte[] bytes = codegen.compile();
    String name = Codegen.classNameOf(fixture.doc().unit(), fixture.doc().module());
    new Loader(Map.of(name, bytes)).verify(name, name);
    check(label + " emits checked class bytes", bytes.length > 8, bytes.length);
  }

  private static void positiveDispatch() throws Exception {
    for (String type : List.of("poly", "prim", "alg", "multi")) {
      emits(type + " DEFAULT", ordinary(type, "default", false));
    }
    for (boolean besideDefault : new boolean[] {false, true}) {
      emits("prim literal twin", ordinary("prim", "lit", besideDefault));
      emits("alg data twin", ordinary("alg", "data", besideDefault));
      emits("multi data twin", ordinary("multi", "data", besideDefault));
    }
  }

  /**
   * A DEFAULT-only algebraic case dispatches nothing: the scrutinee is
   * already WHNF, but WHNF is not necessarily a {@code Con} (GHC leaves a
   * single-method dictionary as a bare function {@code Pap}, forced and
   * bound as-is here — T5913/T7126 superclass selection). The emitter
   * must not {@code checkcast} the scrutinee to {@code ghcjvm.rts.Con},
   * which faults on such values at the case checkcast.
   */
  private static void defaultOnlyAlgSkipsConCheckcast() throws Exception {
    Fixture fixture = ordinary("alg", "default", false);
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (var item : fixture.doc().bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          Verdict verdict = fixture.admission().admitBind(fixture.doc(), bind);
          check("default-only alg admits " + bind.binder().id().name(), verdict.refusal() == null,
              verdict.refusal());
          verdicts.put(verdict.id().key(), verdict);
        }
      }
    }
    Codegen codegen = new Codegen(fixture.admission(), fixture.doc(), verdicts);
    byte[] bytes = codegen.compile();
    String name = Codegen.classNameOf(fixture.doc().unit(), fixture.doc().module());
    new Loader(Map.of(name, bytes)).verify(name, name);
    int conCheckcasts = 0;
    var parsed = java.lang.classfile.ClassFile.of().parse(bytes);
    for (var method : parsed.methods()) {
      var code = method.code().orElse(null);
      if (code == null) continue;
      for (var element : code) {
        if (element instanceof java.lang.classfile.instruction.TypeCheckInstruction typeCheck
            && typeCheck.opcode() == java.lang.classfile.Opcode.CHECKCAST
            && typeCheck.type().asInternalName().equals("ghcjvm/rts/Con")) {
          conCheckcasts++;
        }
      }
    }
    check("default-only alg emits no Con checkcast", conCheckcasts == 0, conCheckcasts);
  }

  private static void existingSpecialCases() throws Exception {
    Object tupleCase = caseBody("multi", con(List.of(Map.of("lit", number(7)), Map.of("lit", number(11)))),
        List.of("int", "int"), 2, "int", List.of(alt("data",
            List.of(binder("first", List.of("int")), binder("second", List.of("int"))), use("first"))));
    emits("two-field tuple keeps existing binder ABI", read(document(List.of(function("entry",
        List.of(binder("seed", List.of("int"))), tupleCase, false)), true, 2)));
    Object vector = caseBody("prim", use("vector"), List.of("vec:16:int8"), 0, "vec:16:int8",
        List.of(alt("default", List.of(), rhs())));
    emits("vector DEFAULT keeps existing narrow admission", read(document(List.of(function("entry",
        List.of(binder("seed", List.of("int")), binder("vector", List.of("vec:16:int8"))), vector, false)), false, 0)));

    for (boolean claimed : new boolean[] {true, false}) {
      // A genuinely nonreturning recursive function, never executed by this check.
      Object loop = Map.of("e", "app", "fun", global("binding", "bottom"),
          "args", List.of(Map.of("var", local("bottomArg"))));
      Object call = Map.of("e", "app", "fun", global("binding", "bottom"),
          "args", List.of(Map.of("var", local("seed"))));
      Object empty = caseBody("prim", call, List.of("int"), 0, "int", List.of());
      Map<String, Object> value = document(List.of(
          function("bottom", List.of(binder("bottomArg", List.of("int"))), loop, claimed),
          function("entry", List.of(binder("seed", List.of("int"))), empty, false)), false, 0);
      value.put("version", "2.2-draft");
      value.put("profile", withJstgAbi(value, "jstg-2.2-draft"));
      Fixture fixture = read(value);
      if (claimed) emits("2.2 empty-alts dead-end path unchanged", fixture);
      else refused("empty-alts missing claim stays refused", fixture,
          "case with no alternatives calls " + MODULE + ".bottom, which carries no dead_end claim");
      value.put("version", "2.1-draft");
      value.put("profile", withJstgAbi(value, "jstg-2.1-draft"));
      // No dead_end key on the older-version fixture, so it reaches the alts guard.
      if (!claimed) {
        try {
          read(value);
        } catch (Json.Refused failure) {
          check("2.1 empty-alts still Reader-refused", failure.getMessage().equals(
              "V6.4: alts is empty on version 2.1-draft; the empty-alts shape needs 2.2-draft"), failure);
          continue;
        }
        throw new AssertionError("2.1 empty alternatives accepted");
      }
    }
  }
}
