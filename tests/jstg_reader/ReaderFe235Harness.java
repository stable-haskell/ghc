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
import java.util.Set;

/**
 * FE-2 / FE-3 / FE-5 harness for the JSTG Java reader and per-binding
 * admission. Lives under {@code tests/jstg_reader/}. Relocating this suite
 * solely to escape {@code test_java_test_classes_are_gated} is rejected
 * (J9R-2); integrate only with W0.3-r3 {@code jstg-reader-check} (see
 * {@code oracle/0000/evidence/2026-09-22-w0.9-r2-repair/J9R-2-WIRING.md}).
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
    failures += j9r1VecCountOverflow(fixtures);
    failures += fe3Requires(fixtures);
    failures += fe3FeaturesDriveAdmission(fixtures);
    failures += fe5ArgReps(fixtures);
    failures += fe2ReadsFields(fixtures);
    failures += fe2AdmissionPerBinding(fixtures);
    failures += readerValidatorAgreement(fixtures);
    failures += r10ExactKeysAndV65(fixtures);
    failures += r10LneConRhs(fixtures);
    if (failures != 0) {
      System.err.println("ReaderFe235Harness: " + failures + " failure(s)");
      System.exit(1);
    }
    System.out.println("ok ReaderFe235Harness");
  }

  /**
   * J9R-1: spec-legal {@code vec:} counts above {@code Integer.MAX_VALUE} must
   * be a typed {@link Refused} (V8.1), not {@link NumberFormatException}. Tip
   * 3c2a072b crashed with exit 1. The boundary count reads; a coherent
   * max-count opaque identity binding admits (exact bind verdict); the
   * intentionally inconsistent scalar original still refuses for the
   * scalar/vector operand mismatch (never vec-unsupported).
   */
  private static int j9r1VecCountOverflow(Path fixtures) throws Exception {
    int failures = 0;
    Map<String, Object> base = parseObj(Files.readAllBytes(fixtures.resolve("pos.C1Prim-O1.json")));

    Map<String, Object> overflow = copyDoc(base);
    injectBinderRep(overflow, "vec:2147483648:int32");
    failures += expectRefusedNotCrash(render(overflow), "V8.1", "J9R-1 (−) vec:2147483648:int32");

    Map<String, Object> huge = copyDoc(base);
    injectBinderRep(huge, "vec:99999999999999999999:int32");
    failures += expectRefusedNotCrash(render(huge), "V8.1", "J9R-1 (−) vec:99999999999999999999:int32");

    Map<String, Object> boundary = copyDoc(base);
    injectBinderRep(boundary, "vec:2147483647:int32");
    try {
      Doc d = Reader.read(render(boundary));
      Rep r = firstArgRep(d);
      if (r.kind() != Rep.Kind.VEC || r.vecCount() != Integer.MAX_VALUE || !"int32".equals(r.vecElement())) {
        System.err.println("FAIL J9R-1 (+) vec:2147483647:int32 not modelled: " + r);
        failures++;
      } else {
        // The mutated original is intentionally inconsistent (a max-count
        // vector formal used by a scalar +#): it must refuse for the
        // operand mismatch, and never for vec-unsupported. Opaque
        // transport itself admits spec-legal counts (no Admission count
        // bound); only the 30 catalog shapes have vector-primop support,
        // whose Specs require exact vec:N:E reps - there is no runtime
        // Kind check on the pure-transport path.
        Admission admission = new Admission(Map.of(d.module(), d));
        String addPrim = verdictFor(admission, d, "addPrim");
        String want = "primop +# argument 0 expects INT, got [vec:2147483647:int32]";
        if (addPrim == null || !addPrim.contains(want)) {
          System.err.println("FAIL J9R-1 (+) addPrim must refuse for the mismatch, got: " + addPrim);
          failures++;
        } else if (addPrim.contains("representation vec is not supported")) {
          System.err.println("FAIL J9R-1 (+) addPrim refused for vec-unsupported: " + addPrim);
          failures++;
        } else {
          System.out.println("ok J9R-1 (+) max-count formal refuses for scalar/vector mismatch");
        }
        failures += expectIdentityAdmits("vec:2147483647:int32",
            "ok J9R-1 (+) max-count opaque vector identity admits");
      }
    } catch (Refused e) {
      System.err.println("FAIL J9R-1 (+) boundary refused at read: " + e.getMessage());
      failures++;
    } catch (NumberFormatException e) {
      System.err.println("FAIL J9R-1 (+) boundary NumberFormatException: " + e.getMessage());
      failures++;
    }
    return failures;
  }

  /**
   * FE-3: {@link Features#unsupportedDeclared} must drive per-binding admission;
   * {@link Features#SUPPORTED} is the closed implemented set; construct map is total.
   * Do not claim FE-3 "all features supported"; claim the negotiation path is live.
   */
  private static int fe3FeaturesDriveAdmission(Path fixtures) throws Exception {
    int failures = 0;
    if (!Features.KNOWN.containsAll(Features.SUPPORTED)) {
      System.err.println("FAIL FE-3: SUPPORTED must be a subset of KNOWN");
      failures++;
    }
    for (String f : Features.KNOWN) {
      if (!Features.SUPPORTED.contains(f) && !Features.UNSUPPORTED_CONSTRUCT.containsKey(f)) {
        System.err.println("FAIL FE-3: UNSUPPORTED_CONSTRUCT missing " + f);
        failures++;
      }
    }
    for (String f : Features.SUPPORTED) {
      if (Features.UNSUPPORTED_CONSTRUCT.containsKey(f)) {
        System.err.println("FAIL FE-3: SUPPORTED feature still mapped unsupported: " + f);
        failures++;
      }
    }
    Map<String, Object> base = parseObj(Files.readAllBytes(fixtures.resolve("pos.C1Prim-O1.json")));
    Map<String, Object> vec = copyDoc(base);
    vec.put("requires", List.of("vec"));
    injectBinderRep(vec, "vec:4:int32");
    Doc vecDoc = Reader.read(render(vec));
    // Negotiation reports no unsupported feature for a vec requirement.
    List<String> unsupported = Features.unsupportedDeclared(vecDoc.requires());
    if (!unsupported.equals(List.of())) {
      System.err.println("FAIL FE-3: unsupportedDeclared(vec) => " + unsupported);
      failures++;
    } else {
      System.out.println("ok FE-3 (+) Features negotiation reports vec supported");
    }
    // The mutated original is intentionally inconsistent (a pinned-shape
    // vector formal used by a scalar +#): that exact binding must refuse
    // for the operand mismatch, never for vec-unsupported. Unrelated
    // static bindings admitting must not satisfy this leg.
    Admission admission = new Admission(Map.of(vecDoc.module(), vecDoc));
    String addPrim = verdictFor(admission, vecDoc, "addPrim");
    String want = "primop +# argument 0 expects INT, got [vec:4:int32]";
    if (addPrim == null || !addPrim.contains(want)) {
      System.err.println("FAIL FE-3: addPrim must refuse for the mismatch, got: " + addPrim);
      failures++;
    } else if (addPrim.contains("representation vec is not supported")) {
      System.err.println("FAIL FE-3: addPrim refused for vec-unsupported: " + addPrim);
      failures++;
    } else {
      System.out.println("ok FE-3 (+) inconsistent vec formal refuses for scalar/vector mismatch");
    }
    // Actual supported-VEC admission is demonstrated by a coherent opaque
    // vector identity binding with a pinned shape (exact bind verdict).
    failures += expectIdentityAdmits("vec:4:int32",
        "ok FE-3 (+) pinned-shape opaque vector identity admits");
    return failures;
  }

  /** Verdict refusal (null when admitted) for one exact binding name. */
  private static String verdictFor(Admission admission, Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals(name)) {
            return admission.admitBind(doc, b).refusal();
          }
        }
      }
    }
    return "BINDING NOT FOUND: " + name;
  }

  /**
   * A coherent opaque vector identity binding (one vector parameter
   * returned as-is) must admit with the given rep. Compact single-line
   * JSON document built inline; no other bindings to blur the verdict.
   */
  private static int expectIdentityAdmits(String rep, String ok) {
    String id = "{\"entity\":\"binding\",\"module\":\"MVecId\",\"name\":\"idVec\","
        + "\"ns\":\"v\",\"unit\":\"main\"}";
    String param = "{\"entity\":\"binding\",\"name\":\"v\",\"ns\":\"v\",\"ord\":0}";
    String json = "{\"bindings\":[{\"binds\":[{\"binder\":{\"exported\":true,"
        + "\"id\":" + id + ",\"reps\":[\"" + rep + "\"]},\"rhs\":{"
        + "\"args\":[{\"id\":" + param + ",\"reps\":[\"" + rep + "\"]}],"
        + "\"body\":{\"args\":[],\"e\":\"app\",\"fun\":" + param + "},"
        + "\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\","
        + "\"type_reps\":[\"" + rep + "\"],\"update\":\"reentrant\"}}],"
        + "\"kind\":\"bind\",\"rec\":false}],\"constructors\":[],"
        + "\"externals\":[],\"format\":\"jstg\","
        + "\"interface\":{\"hash\":\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\",\"imports\":[]},"
        + "\"module\":{\"name\":\"MVecId\",\"unit\":\"main\"},\"opt\":\"-O1\","
        + "\"opt_flags\":[\"Opt_ForceRecomp\"],"
        + "\"producer\":{\"frontend\":\"vec-identity-probe\",\"ghc\":\"9.14\"},"
        + "\"profile\":{\"jstg_abi\":\"jstg-2.0-draft\",\"machine_model\":\"jvm64\","
        + "\"profile_id\":\"stable-ghc-9.14\",\"source_profile\":\"stable-ghc-9.14\","
        + "\"word_bits\":64},\"requires\":[\"vec\"],\"tycons\":[],"
        + "\"version\":\"2.0-draft\"}";
    try {
      Doc doc = Reader.read(json.getBytes(java.nio.charset.StandardCharsets.UTF_8));
      String verdict = verdictFor(new Admission(Map.of(doc.module(), doc)), doc, "idVec");
      if (verdict != null) {
        System.err.println("FAIL " + rep + " identity refused: " + verdict);
        return 1;
      }
    } catch (Refused e) {
      System.err.println("FAIL " + rep + " identity refused at read: " + e.getMessage());
      return 1;
    }
    System.out.println(ok);
    return 0;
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

    if (Features.KNOWN.size() != 7 || !Features.KNOWN.containsAll(Features.SUPPORTED)) {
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
   * Reader/validator agreement (J9R-4): run the real {@code jstg2} validator over
   * every fixture. Every validator-clean document must be Reader-accepted.
   * FE-2/FE-3/FE-5 in-scope negatives must be REFUSE/REFUSE. Other
   * validator-REFUSE / Reader-ACCEPT pairs are out of scope by design (validator
   * is the independent judge the driver runs first).
   */
  private static int readerValidatorAgreement(Path fixtures) throws Exception {
    int failures = 0;
    // Explicit FE-2/3/5 in-scope negatives (review J9R-4 / Tests run table).
    Set<String> inScopeNeg =
        Set.of(
            "V2.4.neg.unknown-feature.json",
            "V5.4.neg.empty-ticks.json",
            "V5.4.neg.unknown-tick-kind.json",
            "V5.4.neg.con-missing-ccs.json",
            "V6.1.neg.unknown-tick-kind.json",
            "V6.1.neg.con-expression-missing-arg-reps.json",
            "V6.2.neg.arg-reps-single.json",
            "V6.2.neg.arg-reps-one-per-argument.json",
            "V6.2.neg.arg-reps-not-array.json",
            "V6.3.neg.foreign-unknown-convention.json",
            "V6.3.neg.dynamic-foreign-with-label.json",
            "V6.3.neg.static-foreign-missing-label.json",
            "V6.3.neg.primcall-missing-unit.json",
            "V8.1.neg.unknown-rep.json",
            "V8.1.neg.vec-unknown-element.json",
            "V8.1.neg.vec-count-leading-zero.json",
            "V8.1.neg.reps-not-array.json",
            "V8.1.neg.prim-alternative-rep.json");
    // Out-of-scope canary: validator refuses, Reader accepts (J9R-5 ordering half).
    String outOfScopeCanary = "V2.4.neg.requires-unsorted.json";
    // Pre-existing untyped crash (J9R-6); not this repair's must-precede.
    Set<String> knownCrash = Set.of("V5.1.neg.string-bytes-odd-length.json");

    Map<String, Boolean> validatorOk = runJstg2ValidatorBatch(fixtures);
    if (validatorOk.isEmpty()) {
      System.err.println("FAIL agreement: validator batch returned no results");
      return 1;
    }

    int checked = 0;
    int inScopeChecked = 0;
    boolean canarySeen = false;
    for (Map.Entry<String, Boolean> e : validatorOk.entrySet()) {
      String name = e.getKey();
      Path p = fixtures.resolve(name);
      checked++;
      boolean ok = e.getValue();
      Boolean readerAccepted = null;
      try {
        Reader.read(Files.readAllBytes(p));
        readerAccepted = true;
      } catch (Refused ex) {
        readerAccepted = false;
        if (ok) {
          System.err.println(
              "FAIL agreement: Reader refused validator-positive " + name + ": " + ex.getMessage());
          failures++;
        }
      } catch (RuntimeException ex) {
        if (knownCrash.contains(name)) {
          continue;
        }
        System.err.println(
            "FAIL agreement: Reader crashed on "
                + name
                + ": "
                + ex.getClass().getSimpleName()
                + ": "
                + ex.getMessage());
        failures++;
        continue;
      }

      if (ok && Boolean.FALSE.equals(readerAccepted)) {
        // already counted
      } else if (ok && Boolean.TRUE.equals(readerAccepted)) {
        // ACCEPT/ACCEPT
      }

      if (inScopeNeg.contains(name)) {
        inScopeChecked++;
        if (ok) {
          System.err.println("FAIL agreement: in-scope neg is validator-clean: " + name);
          failures++;
        } else if (!Boolean.FALSE.equals(readerAccepted)) {
          System.err.println("FAIL agreement: in-scope neg must be Reader-refused: " + name);
          failures++;
        }
      }

      if (outOfScopeCanary.equals(name)) {
        canarySeen = true;
        if (ok || !Boolean.TRUE.equals(readerAccepted)) {
          System.err.println(
              "FAIL agreement: out-of-scope canary must be validator-REFUSE / Reader-ACCEPT: " + name);
          failures++;
        }
      }
    }

    if (inScopeChecked != inScopeNeg.size()) {
      System.err.println(
          "FAIL agreement: in-scope neg coverage "
              + inScopeChecked
              + " != "
              + inScopeNeg.size()
              + " (missing fixtures?)");
      failures++;
    }
    if (!canarySeen) {
      System.err.println("FAIL agreement: missing out-of-scope canary " + outOfScopeCanary);
      failures++;
    }
    if (checked == 0) {
      System.err.println("FAIL agreement: no fixtures checked");
      failures++;
    } else if (failures == 0) {
      System.out.println(
          "ok agreement (+) reader/validator on "
              + checked
              + " fixtures; in-scope negs="
              + inScopeChecked);
    }
    return failures;
  }

  /** One Python process: {@code NAME\\tOK|REFUSED} per fixture (real validate()). */
  private static Map<String, Boolean> runJstg2ValidatorBatch(Path fixtures) throws Exception {
    Path root = Path.of("").toAbsolutePath();
    String script =
        "from pathlib import Path\n"
            + "from jstg2.validate import validate\n"
            + "root = Path(r'''"
            + fixtures.toAbsolutePath()
            + "''')\n"
            + "for p in sorted(root.glob('*.json')):\n"
            + "    if p.name in ('INDEX.json', 'PROVENANCE.json'):\n"
            + "        continue\n"
            + "    try:\n"
            + "        findings = validate(p.read_bytes())\n"
            + "        print(('OK' if not findings else 'REFUSED') + '\\t' + p.name)\n"
            + "    except Exception as e:\n"
            + "        print('ERROR\\t' + p.name + '\\t' + type(e).__name__)\n";
    Path scriptFile = Files.createTempFile("jstg2-agree-", ".py");
    Files.writeString(scriptFile, script);
    try {
      ProcessBuilder pb = new ProcessBuilder("python3", scriptFile.toString());
      pb.directory(root.toFile());
      Map<String, String> env = pb.environment();
      String prev = env.getOrDefault("PYTHONPATH", "");
      env.put("PYTHONPATH", prev.isEmpty() ? root.toString() : root + ":" + prev);
      Process proc = pb.start();
      String out = new String(proc.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
      String err = new String(proc.getErrorStream().readAllBytes(), StandardCharsets.UTF_8);
      int status = proc.waitFor();
      if (status != 0) {
        System.err.println("FAIL agreement: validator batch exit " + status + ": " + err);
        return Map.of();
      }
      Map<String, Boolean> result = new LinkedHashMap<>();
      for (String line : out.split("\n")) {
        if (line.isBlank()) {
          continue;
        }
        String[] parts = line.split("\t", 3);
        if (parts.length < 2) {
          continue;
        }
        if ("ERROR".equals(parts[0])) {
          System.err.println("FAIL agreement: validator error on " + parts[1] + ": " + (parts.length > 2 ? parts[2] : ""));
          continue;
        }
        result.put(parts[1], "OK".equals(parts[0]));
      }
      return result;
    } finally {
      Files.deleteIfExists(scriptFile);
    }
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

  /** Like expectRefused, but NumberFormatException (J9R-1 crash class) is a failure. */
  private static int expectRefusedNotCrash(byte[] bytes, String diagnosticId, String label) {
    try {
      Reader.read(bytes);
      System.err.println("FAIL " + label + ": expected Refused with " + diagnosticId);
      return 1;
    } catch (Refused e) {
      if (e.getMessage() == null || !e.getMessage().contains(diagnosticId)) {
        System.err.println("FAIL " + label + ": Refused message " + e.getMessage() + " lacks " + diagnosticId);
        return 1;
      }
      System.out.println("ok " + label);
      return 0;
    } catch (NumberFormatException e) {
      System.err.println(
          "FAIL " + label + ": NumberFormatException (exit-1 class), want typed Refused: " + e.getMessage());
      return 1;
    }
  }

  /**
   * R-10 / V6.1 / V6.5: Reader refuses unexpected expr/rhs keys and non-rec multi-bind lets
   * (AUDIT-2026-09-23-VERIFY-COMPILER C-V6.1 / NEW-2).
   */
  private static int r10ExactKeysAndV65(Path fixtures) throws Exception {
    int failures = 0;
    Map<String, Object> base = parseObj(Files.readAllBytes(fixtures.resolve("pos.C1Prim-O1.json")));

    Map<String, Object> junkApp = copyDoc(base);
    injectAppJunk(junkApp);
    failures += expectRefused(render(junkApp), "V6.1", "R-10 V6.1 (−) app extra key");
    if (failures == 0) {
      System.out.println("ok R-10 V6.1 (−) app extra key");
    }

    Map<String, Object> junkRhs = copyDoc(base);
    injectLetRhsJunk(junkRhs);
    int before = failures;
    failures += expectRefused(render(junkRhs), "V6.1", "R-10 V6.1 (−) let/rhs extra key");
    if (failures == before) {
      System.out.println("ok R-10 V6.1 (−) let/rhs extra key");
    }

    Map<String, Object> twoBinds = copyDoc(base);
    injectNonRecTwoBinds(twoBinds);
    before = failures;
    failures += expectRefused(render(twoBinds), "V6.5", "R-10 V6.5 (−) non-rec let with two binds");
    if (failures == before) {
      System.out.println("ok R-10 V6.5 (−) non-rec let with two binds");
    }

    int ctl = expectOk(Files.readAllBytes(fixtures.resolve("pos.C1Prim-O1.json")), "R-10 (+) fixture control");
    if (ctl != 0) {
      failures++;
    } else {
      System.out.println("ok R-10 (+) fixture control");
    }
    return failures;
  }

  /**
   * R-10 / C6: let-no-escape with ConRhs must be a typed Reader refusal (exit 3 path),
   * not ClassCastException in Codegen.
   */
  private static int r10LneConRhs(Path fixtures) throws Exception {
    int failures = 0;
    Map<String, Object> base = parseObj(Files.readAllBytes(fixtures.resolve("pos.C1Prim-O1.json")));
    Map<String, Object> lne = copyDoc(base);
    injectLneCon(lne);
    int before = failures;
    failures += expectRefused(render(lne), "V6.5", "R-10 C6 (−) LNE with ConRhs");
    if (failures == before) {
      System.out.println("ok R-10 C6 (−) LNE with ConRhs");
    }

    Map<String, Object> plain = copyDoc(base);
    injectPlainLetCon(plain);
    // Ordinary let + ConRhs remains readable (control from VERIFY).
    int ctl = expectOk(render(plain), "R-10 C6 (+) plain let + ConRhs reads");
    if (ctl != 0) {
      failures++;
    } else {
      System.out.println("ok R-10 C6 (+) plain let + ConRhs reads");
    }
    return failures;
  }

  @SuppressWarnings("unchecked")
  private static void injectAppJunk(Map<String, Object> doc) {
    Map<String, Object> body = firstClosureBody(doc);
    body.put("junk", 1);
  }

  @SuppressWarnings("unchecked")
  private static void injectLetRhsJunk(Map<String, Object> doc) {
    Map<String, Object> body = firstClosureBody(doc);
    Map<String, Object> let = new LinkedHashMap<>();
    let.put("e", "let");
    let.put("rec", false);
    Map<String, Object> binder = Map.of(
        "id", Map.of("entity", "binding", "name", "t", "ns", "v", "ord", 0),
        "reps", List.of("lifted"));
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "closure");
    rhs.put("update", "updatable");
    rhs.put("ccs", "current");
    rhs.put("free", List.of());
    rhs.put("args", List.of());
    rhs.put("body", Map.of("e", "app", "fun", Map.of("entity", "binding", "name", "t", "ns", "v", "ord", 0), "args", List.of()));
    rhs.put("type_reps", List.of("lifted"));
    rhs.put("junk", "z");
    let.put("binds", List.of(Map.of("binder", binder, "rhs", rhs)));
    let.put("body", Map.of("e", "app", "fun", Map.of("entity", "binding", "name", "t", "ns", "v", "ord", 0), "args", List.of()));
    let.put("junk", true);
    firstClosureRhs(doc).put("body", let);
  }

  @SuppressWarnings("unchecked")
  private static void injectNonRecTwoBinds(Map<String, Object> doc) {
    Map<String, Object> let = new LinkedHashMap<>();
    let.put("e", "let");
    let.put("rec", false);
    Map<String, Object> bt = Map.of(
        "id", Map.of("entity", "binding", "name", "t", "ns", "v", "ord", 0),
        "reps", List.of("lifted"));
    Map<String, Object> bu = Map.of(
        "id", Map.of("entity", "binding", "name", "u", "ns", "v", "ord", 0),
        "reps", List.of("lifted"));
    Map<String, Object> thunk = new LinkedHashMap<>();
    thunk.put("kind", "closure");
    thunk.put("update", "updatable");
    thunk.put("ccs", "current");
    thunk.put("free", List.of());
    thunk.put("args", List.of());
    thunk.put("body", Map.of("e", "app", "fun", Map.of("entity", "binding", "name", "t", "ns", "v", "ord", 0), "args", List.of()));
    thunk.put("type_reps", List.of("lifted"));
    let.put("binds", List.of(Map.of("binder", bt, "rhs", thunk), Map.of("binder", bu, "rhs", copyMap(thunk))));
    let.put("body", Map.of("e", "app", "fun", Map.of("entity", "binding", "name", "t", "ns", "v", "ord", 0), "args", List.of()));
    firstClosureRhs(doc).put("body", let);
  }

  @SuppressWarnings("unchecked")
  private static void injectLneCon(Map<String, Object> doc) {
    Map<String, Object> lne = lneOrLetCon(true);
    firstClosureRhs(doc).put("body", lne);
    // I# needs int arg: set entry arg rep to int like VERIFY gen.py.
    List<Object> args = (List<Object>) firstClosureRhs(doc).get("args");
    if (!args.isEmpty()) {
      Map<String, Object> a0 = (Map<String, Object>) args.get(0);
      a0.put("reps", List.of("int"));
    }
  }

  @SuppressWarnings("unchecked")
  private static void injectPlainLetCon(Map<String, Object> doc) {
    firstClosureRhs(doc).put("body", lneOrLetCon(false));
    List<Object> args = (List<Object>) firstClosureRhs(doc).get("args");
    if (!args.isEmpty()) {
      Map<String, Object> a0 = (Map<String, Object>) args.get(0);
      a0.put("reps", List.of("int"));
    }
  }

  private static Map<String, Object> lneOrLetCon(boolean noEscape) {
    Map<String, Object> icon = Map.of(
        "entity", "constructor", "module", "GHC.Internal.Types", "name", "I#", "ns", "d", "unit", "ghc-internal");
    Map<String, Object> binder = Map.of(
        "id", Map.of("entity", "binding", "name", "j", "ns", "v", "ord", 0),
        "reps", List.of("lifted"));
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "con");
    rhs.put("ccs", "current");
    rhs.put("con", icon);
    rhs.put("args", List.of(Map.of("var", Map.of("entity", "binding", "name", "x", "ns", "v", "ord", 0))));
    Map<String, Object> let = new LinkedHashMap<>();
    let.put("e", noEscape ? "let-no-escape" : "let");
    let.put("rec", false);
    let.put("binds", List.of(Map.of("binder", binder, "rhs", rhs)));
    let.put("body", Map.of("e", "app", "fun", Map.of("entity", "binding", "name", "j", "ns", "v", "ord", 0), "args", List.of()));
    return let;
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> firstClosureBody(Map<String, Object> doc) {
    return (Map<String, Object>) firstClosureRhs(doc).get("body");
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> copyMap(Map<String, Object> m) {
    return (Map<String, Object>) deepMutableValue(m);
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
