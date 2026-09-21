// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Json;
import ghcjvm.rts.Json.Refused;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * FE-2 / FE-3 / FE-5 harness for the JSTG Java reader and per-binding
 * admission. Lives under {@code tests/jstg_reader/} (not under
 * {@code jvm/&lt;component&gt;/test}) so {@code test_java_test_classes_are_gated}
 * stays green until W0.3 wires {@code jstg-reader-check}.
 *
 * <p>Run via {@code tests/jstg_reader/test_reader_fe235.py}.
 */
public final class ReaderFe235Harness {
  private ReaderFe235Harness() {}

  public static void main(String[] args) throws Exception {
    if (args.length != 1) {
      System.err.println("usage: ReaderFe235Harness FIXTURES_DIR");
      System.exit(2);
    }
    Path fixtures = Path.of(args[0]);
    int failures = 0;
    failures += fe3Requires(fixtures);
    failures += fe5ArgReps(fixtures);
    failures += fe2ReadsFields(fixtures);
    failures += fe2AdmissionPerBinding(fixtures);
    failures += readerValidatorAgreement(fixtures);
    if (failures != 0) {
      System.err.println("ReaderFe235Harness: " + failures + " failure(s)");
      System.exit(1);
    }
    System.out.println("ok ReaderFe235Harness");
  }

  /** FE-3: unknown feature → V2.4 document refusal; known-but-unsupported → read. */
  private static int fe3Requires(Path fixtures) throws Exception {
    int failures = 0;
    byte[] emptyRequires = Files.readAllBytes(fixtures.resolve("pos.C1Prim-O1.json"));
    failures += expectOk(emptyRequires, "FE-3 (+) pos.C1Prim-O1.json requires []");

    Map<String, Object> quantum = parseObj(emptyRequires);
    quantum.put("requires", List.of("quantum"));
    failures += expectRefused(render(quantum), "V2.4", "FE-3 (−) unknown feature quantum");

    byte[] threads = Files.readAllBytes(fixtures.resolve("V2.4.neg.unknown-feature.json"));
    failures += expectRefused(threads, "V2.4", "FE-3 (−) V2.4.neg.unknown-feature.json");

    byte[] ffi = Files.readAllBytes(fixtures.resolve("pos.F1Ffi-O1.json"));
    Doc ffiDoc = Reader.read(ffi);
    if (!ffiDoc.requires().equals(List.of("ffi"))) {
      System.err.println("FAIL FE-3 (+) pos.F1Ffi-O1.json: requires=" + ffiDoc.requires());
      failures++;
    } else if (!Features.unsupportedDeclared(ffiDoc.requires()).equals(List.of("ffi"))) {
      System.err.println("FAIL FE-3 (+) Admission must see unsupported ffi via Doc.requires()");
      failures++;
    } else {
      System.out.println("ok FE-3 (+) known-but-unsupported ffi carried on Doc.requires()");
    }

    if (Features.KNOWN.size() != 7 || Features.SUPPORTED.size() != 0) {
      System.err.println("FAIL FE-3: KNOWN/SUPPORTED feature set drift");
      failures++;
    }
    return failures;
  }

  /** FE-5: V6.2 — non-empty arg_reps refused with rule id. */
  private static int fe5ArgReps(Path fixtures) throws Exception {
    int failures = 0;
    byte[] nonEmpty = Files.readAllBytes(fixtures.resolve("V6.2.neg.arg-reps-single.json"));
    failures += expectRefused(nonEmpty, "V6.2", "FE-5 (−) V6.2.neg.arg-reps-single.json");
    byte[] empty = Files.readAllBytes(fixtures.resolve("pos.C2Data-O1.json"));
    failures += expectOk(empty, "FE-5 (+) pos.C2Data-O1.json");
    return failures;
  }

  /** FE-2: six fields are read into the model (malformed-only document refusal). */
  private static int fe2ReadsFields(Path fixtures) throws Exception {
    int failures = 0;
    Map<String, Object> base = parseObj(Files.readAllBytes(fixtures.resolve("pos.C1Prim-O1.json")));

    Map<String, Object> vec = copyDoc(base);
    injectBinderRep(vec, "vec:4:int32");
    Doc vecDoc = Reader.read(render(vec));
    Rep r = firstArgRep(vecDoc);
    if (r.kind() != Rep.Kind.VEC || r.vecCount() != 4 || !"int32".equals(r.vecElement())) {
      System.err.println("FAIL FE-2 (+) vec not modelled: " + r);
      failures++;
    }

    Map<String, Object> label = copyDoc(base);
    injectLitBody(label, Map.of("l", "label", "name", "getpid", "what", "function"));
    Lit labelLit = firstBodyLit(Reader.read(render(label)));
    if (!"label".equals(labelLit.kind()) || !"getpid".equals(labelLit.labelName()) || !"function".equals(labelLit.labelWhat())) {
      System.err.println("FAIL FE-2 (+) label not modelled: " + labelLit);
      failures++;
    }

    Map<String, Object> rubbish = copyDoc(base);
    injectLitBody(rubbish, Map.of("l", "rubbish", "reps", List.of("lifted")));
    Lit rubbishLit = firstBodyLit(Reader.read(render(rubbish)));
    if (!"rubbish".equals(rubbishLit.kind()) || rubbishLit.rubbishReps() == null || rubbishLit.rubbishReps().size() != 1) {
      System.err.println("FAIL FE-2 (+) rubbish not modelled: " + rubbishLit);
      failures++;
    }

    Map<String, Object> foreign = copyDoc(base);
    injectOpBody(
        foreign,
        Map.of(
            "conv", "ccall",
            "is_function", true,
            "k", "foreign",
            "label", "malloc",
            "safety", "safe",
            "target", "static"),
        List.of());
    Op fop = firstBodyOp(Reader.read(render(foreign)));
    if (!"foreign".equals(fop.k())
        || !"malloc".equals(fop.name())
        || !"ccall".equals(fop.conv())
        || !"safe".equals(fop.safety())
        || !"static".equals(fop.target())
        || !Boolean.TRUE.equals(fop.isFunction())) {
      System.err.println("FAIL FE-2 (+) foreign not modelled: " + fop);
      failures++;
    }

    Map<String, Object> primcall = copyDoc(base);
    injectOpBody(primcall, Map.of("k", "primcall", "label", "stg_jstgFixturePrim", "unit", "main"), List.of());
    Op pop = firstBodyOp(Reader.read(render(primcall)));
    if (!"primcall".equals(pop.k()) || !"main".equals(pop.unit()) || !"stg_jstgFixturePrim".equals(pop.name())) {
      System.err.println("FAIL FE-2 (+) primcall not modelled: " + pop);
      failures++;
    }

    byte[] ticksDoc = Files.readAllBytes(fixtures.resolve("V2.5.pos.synthetic-ticks-profiling-rubbish-bignat.json"));
    Doc ticks = Reader.read(ticksDoc);
    boolean sawTicks = false;
    for (Item item : ticks.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof ghcjvm.compiler.Jstg.ConRhs con && !con.ticks().isEmpty()) {
            sawTicks = true;
          }
        }
      }
    }
    // Synthetic fixture uses tick expressions and possibly con ticks; reading must succeed.
    if (ticks.requires().isEmpty()) {
      System.err.println("FAIL FE-2 (+) synthetic ticks fixture lost requires");
      failures++;
    } else {
      System.out.println("ok FE-2 (+) synthetic multi-feature document read (ticks seen=" + sawTicks + ")");
    }

    Map<String, Object> badWhat = copyDoc(base);
    injectLitBody(badWhat, Map.of("l", "label", "name", "x", "what", "code"));
    failures += expectRefused(render(badWhat), "V7.2", "FE-2 (−) malformed label what");

    Map<String, Object> badVec = copyDoc(base);
    injectBinderRep(badVec, "vec:01:int32");
    failures += expectRefused(render(badVec), "V8.1", "FE-2 (−) vec leading zero");

    return failures;
  }

  /** Admission refuses the binding that carries foreign; Reader does not refuse the document. */
  private static int fe2AdmissionPerBinding(Path fixtures) throws Exception {
    int failures = 0;
    Map<String, Object> base = parseObj(Files.readAllBytes(fixtures.resolve("pos.C1Prim-O1.json")));
    Map<String, Object> foreign = copyDoc(base);
    injectOpBody(
        foreign,
        Map.of(
            "conv", "ccall",
            "is_function", true,
            "k", "foreign",
            "label", "llabs",
            "safety", "unsafe",
            "target", "static"),
        List.of());
    Doc doc = Reader.read(render(foreign));
    Admission admission = new Admission(Map.of(doc.module(), doc));
    boolean refusedForeign = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null && v.refusal().contains("foreign operation llabs")) {
            refusedForeign = true;
          }
        }
      }
    }
    if (!refusedForeign) {
      System.err.println("FAIL FE-2/ADR0012: expected per-binding foreign operation llabs refusal");
      failures++;
    } else {
      System.out.println("ok FE-2/ADR0012 (+) per-binding foreign operation llabs");
    }
    return failures;
  }

  /**
   * Reader agrees with the validator on requires-bearing positives: both accept
   * the document (Reader does not whole-doc-refuse known features).
   */
  private static int readerValidatorAgreement(Path fixtures) throws Exception {
    int failures = 0;
    String[] positives = {
      "pos.F1Ffi-O1.json",
      "pos.F3PrimCall-O1.json",
      "pos.F4Vec-O1.json",
      "V2.5.pos.synthetic-label-only-ffi.json",
      "V2.5.pos.synthetic-ticks-profiling-rubbish-bignat.json",
    };
    for (String name : positives) {
      Path p = fixtures.resolve(name);
      if (!Files.isRegularFile(p)) {
        System.err.println("FAIL agreement: missing " + name);
        failures++;
        continue;
      }
      try {
        Doc d = Reader.read(Files.readAllBytes(p));
        if (d.requires().isEmpty()) {
          System.err.println("FAIL agreement: " + name + " has empty requires after read");
          failures++;
        } else {
          System.out.println("ok agreement (+) " + name + " requires=" + d.requires());
        }
      } catch (Refused e) {
        System.err.println("FAIL agreement: Reader refused validator-positive " + name + ": " + e.getMessage());
        failures++;
      }
    }
    return failures;
  }

  private static int expectRefused(byte[] bytes, String diagnosticId, String label) {
    try {
      Reader.read(bytes);
      System.err.println("FAIL " + label + ": expected Refused with " + diagnosticId);
      return 1;
    } catch (Refused e) {
      if (e.getMessage() == null || !e.getMessage().contains(diagnosticId)) {
        System.err.println("FAIL " + label + ": Refused message " + e.getMessage() + " lacks " + diagnosticId);
        return 1;
      }
      return 0;
    }
  }

  private static int expectOk(byte[] bytes, String label) {
    try {
      Reader.read(bytes);
      return 0;
    } catch (Refused e) {
      System.err.println("FAIL " + label + ": " + e.getMessage());
      return 1;
    }
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> parseObj(byte[] bytes) throws Refused {
    return deepMutable(Json.parse(bytes));
  }

  private static byte[] render(Map<String, Object> doc) {
    return Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> copyDoc(Map<String, Object> doc) throws Refused {
    return parseObj(render(doc));
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> deepMutable(Object o) {
    Map<String, Object> src = (Map<String, Object>) o;
    Map<String, Object> out = new LinkedHashMap<>();
    for (Map.Entry<String, Object> e : src.entrySet()) {
      out.put(e.getKey(), deepMutableValue(e.getValue()));
    }
    return out;
  }

  @SuppressWarnings("unchecked")
  private static Object deepMutableValue(Object v) {
    if (v instanceof Map<?, ?> m) {
      Map<String, Object> out = new LinkedHashMap<>();
      for (Map.Entry<?, ?> e : m.entrySet()) {
        out.put((String) e.getKey(), deepMutableValue(e.getValue()));
      }
      return out;
    }
    if (v instanceof List<?> list) {
      List<Object> out = new ArrayList<>(list.size());
      for (Object e : list) {
        out.add(deepMutableValue(e));
      }
      return out;
    }
    return v;
  }

  @SuppressWarnings("unchecked")
  private static void injectBinderRep(Map<String, Object> doc, String rep) {
    List<Object> bindings = (List<Object>) doc.get("bindings");
    for (Object item : bindings) {
      Map<String, Object> m = (Map<String, Object>) item;
      if (!"bind".equals(m.get("kind"))) {
        continue;
      }
      List<Object> binds = (List<Object>) m.get("binds");
      Map<String, Object> bind = (Map<String, Object>) binds.get(0);
      Map<String, Object> rhs = (Map<String, Object>) bind.get("rhs");
      if (!"closure".equals(rhs.get("kind"))) {
        continue;
      }
      List<Object> args = (List<Object>) rhs.get("args");
      Map<String, Object> arg0 = (Map<String, Object>) args.get(0);
      arg0.put("reps", List.of(rep));
      rhs.put("type_reps", List.of(rep));
      return;
    }
    throw new IllegalStateException("no closure bind to inject rep into");
  }

  @SuppressWarnings("unchecked")
  private static void injectLitBody(Map<String, Object> doc, Map<String, Object> lit) {
    Map<String, Object> rhs = firstClosureRhs(doc);
    List<Object> args = (List<Object>) rhs.get("args");
    args.clear();
    rhs.put("type_reps", List.of("addr"));
    rhs.put("body", Map.of("e", "lit", "lit", new LinkedHashMap<>(lit)));
  }

  @SuppressWarnings("unchecked")
  private static void injectOpBody(Map<String, Object> doc, Map<String, Object> op, List<Object> args) {
    Map<String, Object> rhs = firstClosureRhs(doc);
    // Keep formals so admission reaches the body (empty args would refuse first).
    rhs.put("type_reps", List.of("int"));
    Map<String, Object> body = new LinkedHashMap<>();
    body.put("e", "op");
    body.put("op", new LinkedHashMap<>(op));
    body.put("args", new ArrayList<>(args));
    body.put("result_reps", List.of("int"));
    rhs.put("body", body);
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> firstClosureRhs(Map<String, Object> doc) {
    List<Object> bindings = (List<Object>) doc.get("bindings");
    for (Object item : bindings) {
      Map<String, Object> m = (Map<String, Object>) item;
      if (!"bind".equals(m.get("kind"))) {
        continue;
      }
      List<Object> binds = (List<Object>) m.get("binds");
      Map<String, Object> bind = (Map<String, Object>) binds.get(0);
      Map<String, Object> rhs = (Map<String, Object>) bind.get("rhs");
      if ("closure".equals(rhs.get("kind"))) {
        return rhs;
      }
    }
    throw new IllegalStateException("no closure rhs");
  }

  private static Rep firstArgRep(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof ghcjvm.compiler.Jstg.Closure cl && !cl.args().isEmpty()) {
            return cl.args().get(0).reps().get(0);
          }
        }
      }
    }
    throw new IllegalStateException("no arg rep");
  }

  private static Lit firstBodyLit(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof ghcjvm.compiler.Jstg.Closure cl && cl.body() instanceof ghcjvm.compiler.Jstg.LitE litE) {
            return litE.lit();
          }
        }
      }
    }
    throw new IllegalStateException("no lit body");
  }

  private static Op firstBodyOp(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof ghcjvm.compiler.Jstg.Closure cl && cl.body() instanceof OpE opE) {
            return opE.op();
          }
        }
      }
    }
    throw new IllegalStateException("no op body");
  }
}
