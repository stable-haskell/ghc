// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.ImportBootstrap;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDesc;
import java.lang.constant.DirectMethodHandleDesc;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * Wave 17 track W17-1: {@code jstg-2.3-draft} verifier-checked optimization
 * facts plus the {@code Loader} {@code ImportBootstrap} allowlist and
 * per-callsite {@code invokedynamic ImportBootstrap} cross-module
 * {@code $direct} calls (ADR 0001/0010/0012 §1c, INV-COMP-001/002).
 *
 * <p>Sections: 2.3 positive intake (validator + reader + admission agree);
 * 2.3 negative fixtures (malformed {@code tag_sig}/{@code strictness}/
 * {@code one_shot}/{@code cpr}, wrong arity, con-RHS placement, keys on
 * older drafts, unknown properties — all refused fail-closed); {@code
 * Loader} acceptance/rejection of the new bootstrap; end-to-end two-module
 * separate compilation with {@code invokedynamic} in the importing JAR;
 * fallback when the target is non-{@code $direct} or registers lazily;
 * {@code tag_sig: "whnf"} {@code Enter} elision with exact results; and a
 * warm ns/op comparison of cross-JAR {@code ImportBootstrap} {@code $direct}
 * against legacy {@code Info.invokeDirect*} dispatch.
 *
 * <p>Validator access is reflective: {@code compiler-test} compiles without
 * validator on its classpath (see {@code PerfCompilerTier1Check}), while the
 * gate runs it with validator on {@code -cp}. A missing validator fails the
 * schema sections closed instead of skipping them.
 *
 * <p>Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link #run}
 * returns nonzero.
 */
public final class Wave17Jstg23AndImportBootstrapCheck {
  private Wave17Jstg23AndImportBootstrapCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    ImportBootstrap.resetForTests();
    try {
      schema23Positive();
    } catch (Throwable t) {
      check("w17-23-positive-ran", false, String.valueOf(t));
    }
    try {
      schema23Negatives();
    } catch (Throwable t) {
      check("w17-23-negatives-ran", false, String.valueOf(t));
    }
    try {
      loaderImport();
    } catch (Throwable t) {
      check("w17-loader-ran", false, String.valueOf(t));
    }
    try {
      crossJarIndy();
    } catch (Throwable t) {
      check("w17-indy-ran", false, String.valueOf(t));
    }
    try {
      crossJarIndy22();
    } catch (Throwable t) {
      check("w17-indy22-ran", false, String.valueOf(t));
    }
    try {
      importFallback();
    } catch (Throwable t) {
      check("w17-fallback-ran", false, String.valueOf(t));
    }
    try {
      whnfElision();
    } catch (Throwable t) {
      check("w17-whnf-ran", false, String.valueOf(t));
    }
    try {
      dataAltLazyField();
    } catch (Throwable t) {
      check("w17-d1-ran", false, String.valueOf(t));
    }
    try {
      multiFunctionLocalBinderCollision();
    } catch (Throwable t) {
      check("w17-collision-ran", false, String.valueOf(t));
    }
    try {
      int sub = Wave17OptFactsLocalCollisionCheck.run();
      check("w17-optfacts-local-collision", sub == 0, "sub-failures=" + sub);
    } catch (Throwable t) {
      check("w17-optfacts-local-collision-ran", false, String.valueOf(t));
    }
    try {
      importBench();
    } catch (Throwable t) {
      check("w17-bench-ran", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ------------------------------------------------------- reflective validator

  /** Validate canonical bytes; null when the validator is unreachable. */
  private static Boolean validatorValid(byte[] doc) throws Exception {
    Class<?> validator;
    try {
      validator = Class.forName("ghcjvm.validator.Validator");
    } catch (ClassNotFoundException e) {
      return null;
    }
    Object validation =
        validator.getMethod("validate", byte[].class).invoke(null, (Object) doc);
    return (boolean) validation.getClass().getMethod("isValid").invoke(validation);
  }

  /** First finding rendered for diagnostics; best effort, never throws. */
  private static String firstFinding(byte[] doc) {
    try {
      Class<?> validator = Class.forName("ghcjvm.validator.Validator");
      Object validation =
          validator.getMethod("validate", byte[].class).invoke(null, (Object) doc);
      Object findings = validation.getClass().getMethod("findings").invoke(validation);
      if (findings instanceof List<?> list && !list.isEmpty()) {
        return String.valueOf(list.get(0));
      }
      return "(no findings)";
    } catch (Throwable t) {
      return "(validator unreachable: " + t + ")";
    }
  }

  // ------------------------------------------------------------- JSON builders

  /** Sorted map: rendered keys are always canonical regardless of put order. */
  private static Map<String, Object> m(Object... kv) {
    Map<String, Object> out = new TreeMap<>();
    for (int i = 0; i < kv.length; i += 2) {
      out.put((String) kv[i], kv[i + 1]);
    }
    return out;
  }

  private static Map<String, Object> gid(String unit, String module, String name) {
    return m("entity", "binding", "module", module, "name", name, "ns", "v", "unit", unit);
  }

  private static Map<String, Object> lid(String name, int ord) {
    return m("entity", "binding", "name", name, "ns", "v", "ord", ord);
  }

  private static Map<String, Object> conId(String unit, String module, String name) {
    return m("entity", "constructor", "module", module, "name", name, "ns", "d", "unit", unit);
  }

  private static Map<String, Object> topBinder(
      String unit, String module, String name, List<String> reps) {
    return m("exported", true, "id", gid(unit, module, name), "reps", reps);
  }

  private static Map<String, Object> localBinder(String name, int ord, List<String> reps) {
    return m("id", lid(name, ord), "reps", reps);
  }

  private static Map<String, Object> facts(
      String tagSig, List<Boolean> oneShot, List<String> strictness, String cpr) {
    Map<String, Object> f = new TreeMap<>();
    if (tagSig != null) {
      f.put("tag_sig", tagSig);
    }
    if (oneShot != null) {
      f.put("one_shot", oneShot);
    }
    if (strictness != null) {
      f.put("strictness", strictness);
    }
    if (cpr != null) {
      f.put("cpr", cpr);
    }
    return f;
  }

  private static Map<String, Object> bindEntry(
      Map<String, Object> binder, Map<String, Object> rhs, Map<String, Object> optFacts) {
    Map<String, Object> e = new TreeMap<>();
    e.put("binder", binder);
    e.put("rhs", rhs);
    if (optFacts != null) {
      e.putAll(optFacts);
    }
    return e;
  }

  private static Map<String, Object> closureRhs(
      List<Object> args, Object body, List<String> typeReps) {
    return m(
        "args", args,
        "body", body,
        "ccs", "dont-care",
        "free", List.of(),
        "kind", "closure",
        "type_reps", typeReps,
        "update", "reentrant");
  }

  private static Map<String, Object> app(Object fun, List<Object> args) {
    return m("args", args, "e", "app", "fun", fun);
  }

  private static Map<String, Object> varArg(Map<String, Object> id) {
    return m("var", id);
  }

  private static Map<String, Object> numLit(String type, String value) {
    return m("l", "number", "type", type, "value", value);
  }

  private static Map<String, Object> litExpr(Map<String, Object> lit) {
    return m("e", "lit", "lit", lit);
  }

  private static Map<String, Object> opPrim(String name, List<Object> args, List<String> reps) {
    return m("args", args, "e", "op", "op", m("k", "primop", "name", name), "result_reps", reps);
  }

  private static Map<String, Object> casePrim(Object scrut, Map<String, Object> binder,
      List<Object> alts) {
    return m(
        "alt_type", m("rep", "int", "t", "prim"),
        "alts", alts,
        "binder", binder,
        "e", "case",
        "scrut", scrut);
  }

  private static Map<String, Object> altDefault(Object rhs) {
    return m("binders", List.of(), "con", m("c", "default"), "rhs", rhs);
  }

  private static Map<String, Object> altLit(Map<String, Object> lit, Object rhs) {
    return m("binders", List.of(), "con", m("c", "lit", "lit", lit), "rhs", rhs);
  }

  private static Map<String, Object> external(
      String unit, String module, String name, int arity, List<String> reps) {
    return m(
        "arity", arity,
        "details", "other",
        "id", gid(unit, module, name),
        "lf", "function",
        "reps", reps);
  }

  private static Map<String, Object> importOf(String module) {
    return m("hash", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", "module", module);
  }

  private static byte[] docBytes(String version, String abi, String unit, String module,
      List<Object> bindings, List<Object> externals, List<Object> imports, List<Object> ctors,
      List<Object> tycons) {
    Map<String, Object> doc = m(
        "bindings", bindings,
        "constructors", ctors,
        "externals", externals,
        "format", "jstg",
        "interface", m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", imports),
        "module", m("name", module, "unit", unit),
        "opt", "-O1",
        "opt_flags", List.of(),
        "producer", m("frontend", "w17-check", "ghc", "9.14"),
        "profile", m(
            "jstg_abi", abi,
            "machine_model", "jvm64",
            "profile_id", "stable-ghc-9.14",
            "source_profile", "stable-ghc-9.14",
            "word_bits", 64),
        "requires", List.of(),
        "tycons", tycons,
        "version", version);
    return Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> bindItem(List<Object> binds, boolean rec) {
    return m("binds", binds, "kind", "bind", "rec", rec);
  }

  // ------------------------------------------------- intake: one function doc

  /** Module W17P: one exported adder with full-house 2.3 facts. */
  private static byte[] positiveDoc(String version, String abi, Map<String, Object> optFacts) {
    Map<String, Object> body = casePrim(
        opPrim("+#", List.of(varArg(lid("px", 0)), varArg(lid("py", 0))), List.of("int")),
        localBinder("s", 0, List.of("int")),
        List.of(altDefault(app(lid("s", 0), List.of()))));
    Map<String, Object> rhsFixed = closureRhs(
        List.of(localBinder("px", 0, List.of("int")), localBinder("py", 0, List.of("int"))),
        body, List.of("int"));
    Map<String, Object> entry =
        bindEntry(topBinder("u", "W17P", "p", List.of("int")), rhsFixed, optFacts);
    return docBytes(version, abi, "u", "W17P", List.of(bindItem(List.of(entry), false)),
        List.of(), List.of(), List.of(), List.of());
  }

  private static Map<String, Object> fullFacts() {
    return facts("whnf", List.of(true, true), List.of("S", "S"), "none");
  }

  private static String readerRefusal(byte[] doc) {
    try {
      Reader.read(doc);
      return null;
    } catch (Json.Refused r) {
      return r.getMessage();
    }
  }

  // ------------------------------------------------------------ schema sections

  private static void schema23Positive() throws Exception {
    byte[] doc = positiveDoc("2.3-draft", "jstg-2.3-draft", fullFacts());
    Boolean valid = validatorValid(doc);
    if (valid == null) {
      check("w17-23-positive-validator-present", false, "validator classes absent from -cp");
      return;
    }
    check("w17-23-positive-validator", valid, firstFinding(doc));
    String refusal = null;
    Doc parsed = null;
    try {
      parsed = Reader.read(doc);
    } catch (Json.Refused r) {
      refusal = r.getMessage();
    }
    check("w17-23-positive-reader", refusal == null, refusal);
    if (parsed == null) {
      return;
    }
    Admission admission = new Admission(Map.of(parsed.module(), parsed));
    boolean admitted = true;
    String detail = null;
    for (Item item : parsed.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(parsed, b);
          if (v.refusal() != null) {
            admitted = false;
            detail = v.refusal();
          }
        }
      }
    }
    check("w17-23-positive-admission", admitted, detail);
    check("w17-23-positive-facts-filed",
        ImportDirectLowering.optFactsFor(parsed, parsed.bindings().stream()
            .filter(i -> i instanceof BindGroup)
            .flatMap(i -> ((BindGroup) i).binds().stream())
            .findFirst().orElseThrow().binder().id().key()) != null,
        "facts missing from registry");
    // A 2.0-draft document without facts still validates and reads (100%
    // prebuilt-output compatibility).
    byte[] legacy = positiveDoc("2.0-draft", "jstg-2.0-draft", null);
    Boolean legacyValid = validatorValid(legacy);
    check("w17-20-legacy-validator", Boolean.TRUE.equals(legacyValid), firstFinding(legacy));
    check("w17-20-legacy-reader", readerRefusal(legacy) == null, readerRefusal(legacy));
  }

  /** One negative: swap the positive entry's facts (or version) and assert refusal. */
  private static byte[] negativeDoc(Map<String, Object> optFacts, String version, String abi,
      boolean unknownProp) {
    Map<String, Object> body = casePrim(
        opPrim("+#", List.of(varArg(lid("px", 0)), varArg(lid("py", 0))), List.of("int")),
        localBinder("s", 0, List.of("int")),
        List.of(altDefault(app(lid("s", 0), List.of()))));
    Map<String, Object> rhs = closureRhs(
        List.of(localBinder("px", 0, List.of("int")), localBinder("py", 0, List.of("int"))),
        body, List.of("int"));
    Map<String, Object> entry =
        bindEntry(topBinder("u", "W17P", "p", List.of("int")), rhs, optFacts);
    if (unknownProp) {
      entry.put("tag_sigz", "whnf");
    }
    return docBytes(version, abi, "u", "W17P", List.of(bindItem(List.of(entry), false)),
        List.of(), List.of(), List.of(), List.of());
  }

  /** Negative doc with a constructor RHS carrying {@code one_shot}. */
  private static byte[] conFactsDoc() {
    Map<String, Object> conRhs = m(
        "args", List.of(),
        "ccs", "dont-care",
        "con", conId("u", "W17P", "MkU"),
        "kind", "con");
    Map<String, Object> entry = bindEntry(topBinder("u", "W17P", "g", List.of("lifted")), conRhs,
        facts(null, List.of(true), null, null));
    List<Object> ctors = List.of(m(
        "field_reps", List.of(),
        "id", conId("u", "W17P", "MkU"),
        "rep_arity", 0,
        "tag", 1,
        "tycon", m("entity", "tycon", "module", "W17P", "name", "U", "ns", "t", "unit", "u")));
    List<Object> tycons = List.of(m(
        "constructors", List.of(m("id", conId("u", "W17P", "MkU"), "tag", 1)),
        "id", m("entity", "tycon", "module", "W17P", "name", "U", "ns", "t", "unit", "u")));
    return docBytes("2.3-draft", "jstg-2.3-draft", "u", "W17P",
        List.of(bindItem(List.of(entry), false)), List.of(), List.of(), ctors, tycons);
  }

  private static void schema23Negatives() throws Exception {
    record Neg(String name, byte[] doc, boolean expectReaderVopt) {}
    List<Neg> negs = List.of(
        new Neg("bad-tag-sig",
            negativeDoc(facts("evaluated", null, null, null), "2.3-draft", "jstg-2.3-draft", false),
            true),
        new Neg("bad-cpr",
            negativeDoc(facts(null, null, null, "boxed"), "2.3-draft", "jstg-2.3-draft", false),
            true),
        new Neg("strictness-arity",
            negativeDoc(facts(null, null, List.of("S"), null), "2.3-draft", "jstg-2.3-draft", false),
            true),
        new Neg("strictness-token",
            negativeDoc(facts(null, null, List.of("S", "X"), null), "2.3-draft", "jstg-2.3-draft",
                false),
            true),
        new Neg("oneshot-arity",
            negativeDoc(facts(null, List.of(true), null, null), "2.3-draft", "jstg-2.3-draft",
                false),
            true),
        new Neg("facts-on-2.0",
            negativeDoc(fullFacts(), "2.0-draft", "jstg-2.0-draft", false), true),
        new Neg("facts-on-2.2",
            negativeDoc(fullFacts(), "2.2-draft", "jstg-2.2-draft", false), true),
        new Neg("oneshot-on-con", conFactsDoc(), true));
    for (Neg neg : negs) {
      Boolean valid = validatorValid(neg.doc());
      if (valid == null) {
        check("w17-neg-validator-present", false, "validator classes absent from -cp");
        return;
      }
      check("w17-neg-validator-" + neg.name(), !valid,
          valid ? "accepted" : firstFinding(neg.doc()));
      String refusal = readerRefusal(neg.doc());
      boolean refused = refusal != null
          && (!neg.expectReaderVopt() || refusal.contains("V-opt"));
      check("w17-neg-reader-" + neg.name(), refused, refusal);
    }
    // Non-boolean one_shot and unknown properties: structure-level refusals.
    Map<String, Object> nonBool = new TreeMap<>(fullFacts());
    nonBool.put("one_shot", List.of("yes"));
    byte[] nonBoolDoc =
        negativeDoc(nonBool, "2.3-draft", "jstg-2.3-draft", false);
    Boolean nonBoolValid = validatorValid(nonBoolDoc);
    check("w17-neg-validator-oneshot-nonbool", !Boolean.TRUE.equals(nonBoolValid),
        Boolean.TRUE.equals(nonBoolValid) ? "accepted" : firstFinding(nonBoolDoc));
    check("w17-neg-reader-oneshot-nonbool", readerRefusal(nonBoolDoc) != null,
        readerRefusal(nonBoolDoc));
    byte[] unknownPropDoc =
        negativeDoc(fullFacts(), "2.3-draft", "jstg-2.3-draft", true);
    Boolean unknownValid = validatorValid(unknownPropDoc);
    check("w17-neg-validator-unknown-prop", !Boolean.TRUE.equals(unknownValid),
        Boolean.TRUE.equals(unknownValid) ? "accepted" : firstFinding(unknownPropDoc));
    String unknownRefusal = readerRefusal(unknownPropDoc);
    check("w17-neg-reader-unknown-prop",
        unknownRefusal != null && unknownRefusal.contains("V-opt"), unknownRefusal);
  }

  // ------------------------------------------------------------ Loader section

  /** Minimal {@code Code} subclass carrying one {@code invokedynamic} site. */
  private static byte[] indyClass(String bsmOwner, String bsmName, String bsmDesc, String callName,
      String callDesc, List<? extends ConstantDesc> bsmArgs) {
    Object warm = java.lang.constant.ConstantDescs.CD_void;
    if (warm == null) {
      throw new AssertionError("unreachable");
    }
    ClassDesc ownerDesc = ClassDesc.of(bsmOwner.replace('/', '.'));
    java.lang.constant.MethodTypeDesc bsmType =
        java.lang.constant.MethodTypeDesc.ofDescriptor(bsmDesc);
    DirectMethodHandleDesc bsm = java.lang.constant.MethodHandleDesc.ofMethod(
        DirectMethodHandleDesc.Kind.STATIC, ownerDesc, bsmName, bsmType);
    java.lang.constant.DynamicCallSiteDesc dcsd = java.lang.constant.DynamicCallSiteDesc.of(
        bsm, callName, java.lang.constant.MethodTypeDesc.ofDescriptor(callDesc),
        bsmArgs.toArray(new ConstantDesc[0]));
    return ClassFile.of()
        .build(ClassDesc.of("hs.w17.T"), clb -> {
          clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
          clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL);
          clb.withMethodBody("run",
              java.lang.constant.MethodTypeDesc.ofDescriptor(callDesc),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cob -> {
                // (Fiber, long, long) -> int lanes only.
                cob.aload(0);
                cob.lload(1);
                cob.lload(3);
                cob.invokedynamic(dcsd);
                cob.ireturn();
              });
        });
  }

  private static boolean refuses(byte[] bytes) {
    try {
      Loader.check("hs/w17/T", "hs/w17/T", bytes);
      return false;
    } catch (Loader.Rejected e) {
      return true;
    }
  }

  private static final String IMPORT_DESC = ImportBootstrap.BOOTSTRAP_DESC;

  private static void loaderImport() {
    byte[] good = indyClass("ghcjvm/rts/ImportBootstrap", "bootstrap", IMPORT_DESC, "runDirect",
        "(Lghcjvm/rts/Fiber;JJ)I", List.<ConstantDesc>of("u", "W17A", "addMul", 2));
    try {
      Loader.check("hs/w17/T", "hs/w17/T", good);
      check("w17-loader-accept", true, null);
    } catch (Loader.Rejected e) {
      check("w17-loader-accept", false, String.valueOf(e));
    }
    byte[] forgedOwner = indyClass("hs/w17/T", "evil", IMPORT_DESC, "runDirect",
        "(Lghcjvm/rts/Fiber;JJ)I", List.<ConstantDesc>of("u", "W17A", "addMul", 2));
    check("w17-loader-forged-owner", refuses(forgedOwner), "forged owner accepted");
    byte[] forgedName =
        indyClass("ghcjvm/rts/ImportBootstrap", "nope", IMPORT_DESC, "runDirect",
            "(Lghcjvm/rts/Fiber;JJ)I", List.<ConstantDesc>of("u", "W17A", "addMul", 2));
    check("w17-loader-forged-name", refuses(forgedName), "unknown bootstrap accepted");
    byte[] forgedDesc = indyClass("ghcjvm/rts/ImportBootstrap", "bootstrap",
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;",
        "runDirect", "(Lghcjvm/rts/Fiber;JJ)I", List.<ConstantDesc>of("u", "W17A", "addMul", 2));
    check("w17-loader-forged-desc", refuses(forgedDesc), "wrong descriptor accepted");
    byte[] forgedArgCount = indyClass("ghcjvm/rts/ImportBootstrap", "bootstrap", IMPORT_DESC,
        "runDirect", "(Lghcjvm/rts/Fiber;JJ)I", List.<ConstantDesc>of("u", "W17A", "addMul"));
    check("w17-loader-forged-arity", refuses(forgedArgCount), "short arg list accepted");
    byte[] forgedArgType = indyClass("ghcjvm/rts/ImportBootstrap", "bootstrap", IMPORT_DESC,
        "runDirect", "(Lghcjvm/rts/Fiber;JJ)I", List.<ConstantDesc>of("u", "W17A", "addMul", "2"));
    check("w17-loader-forged-argtype", refuses(forgedArgType), "string arity accepted");
    byte[] forgedHandle = indyClass("ghcjvm/rts/ImportBootstrap", "bootstrap", IMPORT_DESC,
        "runDirect", "(Lghcjvm/rts/Fiber;JJ)I",
        List.<ConstantDesc>of("u", "W17A",
            java.lang.constant.MethodHandleDesc.ofMethod(DirectMethodHandleDesc.Kind.STATIC,
                ClassDesc.of("hs.w17.T"), "evil",
                java.lang.constant.MethodTypeDesc.ofDescriptor("()V")),
            2));
    check("w17-loader-forged-handle", refuses(forgedHandle), "handle bootstrap arg accepted");
    byte[] forgedClass = indyClass("ghcjvm/rts/ImportBootstrap", "bootstrap", IMPORT_DESC,
        "runDirect", "(Lghcjvm/rts/Fiber;JJ)I",
        List.<ConstantDesc>of("u", "W17A", ClassDesc.of("hs.w17.T"), 2));
    check("w17-loader-forged-class", refuses(forgedClass), "class bootstrap arg accepted");
  }

  // ------------------------------------------------------------ compile helpers

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Map<String, Admission.Verdict> admitAll(Admission admission, Doc doc)
      throws Exception {
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    return verdicts;
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  /** True when some {@code invokedynamic} is bootstrapped by {@code owner}. */
  private static boolean hasIndyOwner(byte[] bytes, String owner) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeDynamicInstruction indy) {
          DirectMethodHandleDesc bsm = indy.bootstrapMethod();
          if (bsm != null && bsm.owner().equals(ClassDesc.of(owner))) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static int countThunkProbes(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof TypeCheckInstruction inst && inst.opcode() == Opcode.INSTANCEOF
            && inst.type().asInternalName().equals("ghcjvm/rts/Thunk")) {
          n++;
        }
      }
    }
    return n;
  }

  /** Method-level probe breakdown for failure diagnostics. */
  private static String probeBreakdown(byte[] bytes) throws Exception {
    StringBuilder out = new StringBuilder();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      int n = 0;
      for (CodeElement el : codeOf(m)) {
        if (el instanceof TypeCheckInstruction inst && inst.opcode() == Opcode.INSTANCEOF
            && inst.type().asInternalName().equals("ghcjvm/rts/Thunk")) {
          n++;
        }
      }
      if (n > 0) {
        if (out.length() > 0) {
          out.append(' ');
        }
        out.append(m.methodName().stringValue()).append('=').append(n);
      }
    }
    return out.toString();
  }

  /** Run to completion across scheduler-quantum yields; returns yield count. */
  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, arity, argReps, resultReps);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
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

  // ------------------------------------------------------------ two-module docs

  /** {@code f x y = case (x *# y) of s -> s} with 2.3 facts. */
  private static Map<String, Object> mulBind(String unit, String module) {
    return mulBindWith(unit, module, facts("whnf", List.of(true, true), List.of("S", "S"), "none"));
  }

  /** Same shape without frontend facts (2.2-draft: intra-module WHNF only). */
  private static Map<String, Object> mulBindWith(String unit, String module, Map<String, Object> f) {
    Map<String, Object> body = casePrim(
        opPrim("*#", List.of(varArg(lid("ma", 0)), varArg(lid("mb", 0))), List.of("int")),
        localBinder("s", 0, List.of("int")),
        List.of(altDefault(app(lid("s", 0), List.of()))));
    return bindEntry(topBinder(unit, module, "addMul", List.of("int")),
        closureRhs(
            List.of(localBinder("ma", 0, List.of("int")), localBinder("mb", 0, List.of("int"))),
            body, List.of("int")),
        f);
  }

  /** {@code stepCon x = case (x +# 1#) of t -> t} with 2.3 facts. */
  private static Map<String, Object> stepBind(String unit, String module) {
    return stepBindWith(unit, module, facts("whnf", List.of(true), List.of("S"), "none"));
  }

  /** Same shape without frontend facts (2.2-draft: intra-module WHNF only). */
  private static Map<String, Object> stepBindWith(
      String unit, String module, Map<String, Object> f) {
    Map<String, Object> body = casePrim(
        opPrim("+#",
            List.of(varArg(lid("sc", 0)), m("lit", numLit("int", "1"))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(app(lid("t", 0), List.of()))));
    return bindEntry(topBinder(unit, module, "stepCon", List.of("int")),
        closureRhs(List.of(localBinder("sc", 0, List.of("int"))), body, List.of("int")), f);
  }

  private static byte[] moduleABytes() {
    Map<String, Object> mutualA = mutualBindA();
    return docBytes("2.3-draft", "jstg-2.3-draft", "u", "W17A",
        List.of(bindItem(List.of(mulBind("u", "W17A"), stepBind("u", "W17A"), mutualA), false)),
        List.of(external("u", "W17B", "mutualB", 1, List.of("int"))),
        List.of(importOf("W17B")), List.of(), List.of());
  }

  /** 2.2-draft twin of {@link #moduleABytes}: same shapes, no opt facts. */
  private static byte[] moduleABytes22() {
    Map<String, Object> mutualA = mutualBindAWith(null);
    return docBytes("2.2-draft", "jstg-2.2-draft", "u", "W17A",
        List.of(bindItem(
            List.of(mulBindWith("u", "W17A", null), stepBindWith("u", "W17A", null), mutualA),
            false)),
        List.of(external("u", "W17B", "mutualB", 1, List.of("int"))),
        List.of(importOf("W17B")), List.of(), List.of());
  }

  private static Map<String, Object> mutualBindA() {
    return mutualBindAWith(facts("whnf", List.of(true), List.of("S"), "none"));
  }

  private static Map<String, Object> mutualBindAWith(Map<String, Object> f) {
    Map<String, Object> inner = casePrim(
        app(gid("u", "W17B", "mutualB"), List.of(varArg(lid("nm", 0)))),
        localBinder("r", 0, List.of("int")),
        List.of(altDefault(app(lid("r", 0), List.of()))));
    Map<String, Object> dec = casePrim(
        opPrim("-#", List.of(varArg(lid("n", 0)), m("lit", numLit("int", "1"))), List.of("int")),
        localBinder("nm", 0, List.of("int")), List.of(altDefault(inner)));
    Map<String, Object> body = casePrim(app(lid("n", 0), List.of()),
        localBinder("nz", 0, List.of("int")),
        List.of(altDefault(dec), altLit(numLit("int", "0"), litExpr(numLit("int", "0")))));
    return bindEntry(topBinder("u", "W17A", "mutualA", List.of("int")),
        closureRhs(List.of(localBinder("n", 0, List.of("int"))), body, List.of("int")), f);
  }

  private static byte[] moduleBBytes() {
    return moduleBBytesWith(
        facts("whnf", List.of(true, true), List.of("S", "S"), "none"),
        facts("whnf", List.of(true), List.of("S"), "none"), "2.3-draft", "jstg-2.3-draft");
  }

  /** 2.2-draft twin of {@link #moduleBBytes}: same shapes, no opt facts. */
  private static byte[] moduleBBytes22() {
    return moduleBBytesWith(null, null, "2.2-draft", "jstg-2.2-draft");
  }

  private static byte[] moduleBBytesWith(
      Map<String, Object> goFacts, Map<String, Object> mutualFacts, String version, String abi) {
    Map<String, Object> inner = casePrim(
        app(gid("u", "W17A", "stepCon"), List.of(varArg(lid("s", 0)))),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(app(lid("t", 0), List.of()))));
    Map<String, Object> goBody = casePrim(
        app(gid("u", "W17A", "addMul"),
            List.of(varArg(lid("ga", 0)), varArg(lid("gb", 0)))),
        localBinder("s", 0, List.of("int")), List.of(altDefault(inner)));
    Map<String, Object> go = bindEntry(topBinder("u", "W17B", "go", List.of("int")),
        closureRhs(
            List.of(localBinder("ga", 0, List.of("int")), localBinder("gb", 0, List.of("int"))),
            goBody, List.of("int")),
        goFacts);
    Map<String, Object> innerB = casePrim(
        app(gid("u", "W17A", "mutualA"), List.of(varArg(lid("nm", 0)))),
        localBinder("r", 0, List.of("int")),
        List.of(altDefault(app(lid("r", 0), List.of()))));
    Map<String, Object> decB = casePrim(
        opPrim("-#", List.of(varArg(lid("n", 0)), m("lit", numLit("int", "1"))), List.of("int")),
        localBinder("nm", 0, List.of("int")), List.of(altDefault(innerB)));
    Map<String, Object> mutualBBody = casePrim(app(lid("n", 0), List.of()),
        localBinder("nz", 0, List.of("int")),
        List.of(altDefault(decB), altLit(numLit("int", "0"), litExpr(numLit("int", "0")))));
    Map<String, Object> mutualB = bindEntry(topBinder("u", "W17B", "mutualB", List.of("int")),
        closureRhs(List.of(localBinder("n", 0, List.of("int"))), mutualBBody, List.of("int")),
        mutualFacts);
    return docBytes(version, abi, "u", "W17B",
        List.of(bindItem(List.of(go, mutualB), false)),
        List.of(
            external("u", "W17A", "addMul", 2, List.of("int", "int")),
            external("u", "W17A", "stepCon", 1, List.of("int")),
            external("u", "W17A", "mutualA", 1, List.of("int"))),
        List.of(importOf("W17A")), List.of(), List.of());
  }

  // ------------------------------------------------- end-to-end two-module run

  private record TwoMods(Compiled a, Compiled b) {}

  private static TwoMods compileTwo(byte[] bytesA, byte[] bytesB) throws Exception {
    Doc da = Reader.read(bytesA);
    Doc db = Reader.read(bytesB);
    Admission admission = new Admission(Map.of(da.module(), da, db.module(), db));
    Map<String, Admission.Verdict> va = admitAll(admission, da);
    Map<String, Admission.Verdict> vb = admitAll(admission, db);
    Codegen cga = new Codegen(admission, da, va);
    Codegen cgb = new Codegen(admission, db, vb);
    return new TwoMods(
        new Compiled(cga, cga.compile(), new ArrayList<>(va.values())),
        new Compiled(cgb, cgb.compile(), new ArrayList<>(vb.values())));
  }

  private static Map<String, byte[]> filesOf(TwoMods mods) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(mods.a.cg().className + ".class", mods.a.bytes());
    files.put(mods.a.cg().className + ".link.json",
        mods.a.cg().manifest(mods.a.order()).getBytes(StandardCharsets.UTF_8));
    files.put(mods.b.cg().className + ".class", mods.b.bytes());
    files.put(mods.b.cg().className + ".link.json",
        mods.b.cg().manifest(mods.b.order()).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  private static void crossJarIndy() throws Exception {
    TwoMods mods = compileTwo(moduleABytes(), moduleBBytes());
    // The importing JAR links cross-module $direct calls through
    // ImportBootstrap; the legacy Info trampoline path is gone there.
    check("w17-indy-present",
        hasIndyOwner(mods.b.bytes(), "ghcjvm.rts.ImportBootstrap"), "no ImportBootstrap indy in B");
    check("w17-no-legacy-w2",
        !hasInvoke(mods.b.bytes(), "ghcjvm.rts.Info", "invokeDirectW2"), "legacy invokeDirectW2");
    check("w17-no-legacy-w1",
        !hasInvoke(mods.b.bytes(), "ghcjvm.rts.Info", "invokeDirectW1"), "legacy invokeDirectW1");
    // The emitted importing class passes the Loader allowlist itself.
    try {
      Loader.check(mods.b.cg().className, mods.b.cg().className, mods.b.bytes());
      check("w17-indy-loader-clean", true, null);
    } catch (Loader.Rejected e) {
      check("w17-indy-loader-clean", false, String.valueOf(e));
    }
    Map<String, byte[]> files = filesOf(mods);
    Info goInfo = new Linker(files).link("W17B", "go", 2, List.of("int", "int"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 6L;
    f.w[1] = 7L;
    f.next = goInfo;
    runToDone(f);
    check("w17-indy-exact", f.w[0] == 43L, "w0=" + f.w[0]);
    check("w17-indy-depth", f.directDepth == 0, "depth=" + f.directDepth);
    // Cross-JAR mutual recursion terminates through the bounce lane.
    Info mutualInfo =
        new Linker(files).link("W17B", "mutualB", 1, List.of("int"), List.of("int"));
    Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f2.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f2.faultMessage());
    }
    f2.pushInfo(Stop.frame(1, 0));
    f2.w[0] = 3L;
    f2.next = mutualInfo;
    runToDone(f2);
    check("w17-mutual-exact", f2.w[0] == 0L, "w0=" + f2.w[0]);
    // The linker published the callee for direct linkage.
    check("w17-published", ImportBootstrap.lookup("u", "W17A", "addMul") != null,
        "addMul not published");
    // Same coordinates resolve to a frozen ConstantCallSite now.
    java.lang.invoke.MethodType directType = java.lang.invoke.MethodType.methodType(int.class,
        Fiber.class, long.class, long.class);
    java.lang.invoke.CallSite cs = ImportBootstrap.bootstrap(
        java.lang.invoke.MethodHandles.lookup(), "runDirect", directType, "u", "W17A", "addMul",
        2);
    check("w17-direct-site", cs instanceof java.lang.invoke.ConstantCallSite,
        cs.getClass().getSimpleName());
  }

  /**
   * W17-int: the 2.2-draft caller read through {@link Reader} links the
   * same cross-module {@code $direct} calls through per-callsite
   * {@code invokedynamic ImportBootstrap} and runs end-to-end across
   * separately compiled JARs (same shapes as {@link #crossJarIndy}, no
   * frontend facts). Additive: no 2.3 assertion above is weakened.
   */
  private static void crossJarIndy22() throws Exception {
    TwoMods mods = compileTwo(moduleABytes22(), moduleBBytes22());
    check("w17-indy22-present",
        hasIndyOwner(mods.b.bytes(), "ghcjvm.rts.ImportBootstrap"), "no ImportBootstrap indy in B");
    check("w17-indy22-no-legacy-w2",
        !hasInvoke(mods.b.bytes(), "ghcjvm.rts.Info", "invokeDirectW2"), "legacy invokeDirectW2");
    check("w17-indy22-no-legacy-w1",
        !hasInvoke(mods.b.bytes(), "ghcjvm.rts.Info", "invokeDirectW1"), "legacy invokeDirectW1");
    try {
      Loader.check(mods.b.cg().className, mods.b.cg().className, mods.b.bytes());
      check("w17-indy22-loader-clean", true, null);
    } catch (Loader.Rejected e) {
      check("w17-indy22-loader-clean", false, String.valueOf(e));
    }
    Map<String, byte[]> files = filesOf(mods);
    Info goInfo = new Linker(files).link("W17B", "go", 2, List.of("int", "int"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 6L;
    f.w[1] = 7L;
    f.next = goInfo;
    runToDone(f);
    check("w17-indy22-exact", f.w[0] == 43L, "w0=" + f.w[0]);
    check("w17-indy22-depth", f.directDepth == 0, "depth=" + f.directDepth);
    Info mutualInfo =
        new Linker(files).link("W17B", "mutualB", 1, List.of("int"), List.of("int"));
    Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f2.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f2.pushInfo(Stop.frame(1, 0));
    f2.w[0] = 3L;
    f2.next = mutualInfo;
    runToDone(f2);
    check("w17-indy22-mutual-exact", f2.w[0] == 0L, "w0=" + f2.w[0]);
    check("w17-indy22-published", ImportBootstrap.lookup("u", "W17A", "addMul") != null,
        "addMul not published");
    java.lang.invoke.MethodType directType = java.lang.invoke.MethodType.methodType(int.class,
        Fiber.class, long.class, long.class);
    java.lang.invoke.CallSite cs = ImportBootstrap.bootstrap(
        java.lang.invoke.MethodHandles.lookup(), "runDirect", directType, "u", "W17A", "addMul",
        2);
    check("w17-indy22-direct-site", cs instanceof java.lang.invoke.ConstantCallSite,
        cs.getClass().getSimpleName());
  }

  // ------------------------------------------------- WHNF elision + benchmark

  /** Case on a lifted formal with the evaluated case binder tail-entered: 2.3 vs 2.2. */
  private static byte[] wDoc(String version, String abi, Map<String, Object> goFacts) {
    Map<String, Object> goBody = m(
        "alt_type", m("t", "alg", "tycon",
            m("entity", "tycon", "module", "W17W", "name", "U", "ns", "t", "unit", "u")),
        "alts", List.of(m("binders", List.of(),
            "con", m("c", "data", "con", conId("u", "W17W", "MkU")),
            "rhs", app(lid("b", 0), List.of()))),
        "binder", localBinder("b", 0, List.of("lifted")),
        "e", "case",
        "scrut", app(lid("x", 0), List.of()));
    Map<String, Object> go = bindEntry(topBinder("u", "W17W", "go", List.of("lifted")),
        closureRhs(List.of(localBinder("x", 0, List.of("lifted"))), goBody, List.of("lifted")),
        goFacts);
    List<Object> ctors = List.of(m("field_reps", List.of(), "id", conId("u", "W17W", "MkU"),
        "rep_arity", 0, "tag", 1,
        "tycon", m("entity", "tycon", "module", "W17W", "name", "U", "ns", "t", "unit", "u")));
    List<Object> tycons = List.of(m(
        "constructors", List.of(m("id", conId("u", "W17W", "MkU"), "tag", 1)),
        "id", m("entity", "tycon", "module", "W17W", "name", "U", "ns", "t", "unit", "u")));
    return docBytes(version, abi, "u", "W17W", List.of(bindItem(List.of(go), false)), List.of(),
        List.of(), ctors, tycons);
  }

  private static void whnfElision() throws Exception {
    byte[] doc23 = wDoc("2.3-draft", "jstg-2.3-draft",
        facts("whnf", List.of(true), List.of("S"), "none"));
    byte[] doc22 = wDoc("2.2-draft", "jstg-2.2-draft", null);
    Boolean valid23 = validatorValid(doc23);
    if (valid23 == null) {
      check("w17-whnf-validator-present", false, "validator classes absent from -cp");
      return;
    }
    check("w17-whnf-validator", valid23, firstFinding(doc23));
    Doc parsed23 = Reader.read(doc23);
    Doc parsed22 = Reader.read(doc22);
    // Predicate wiring: frontend fact, intra-module propagation (evaluated
    // case binder), live on every Reader-registered draft (W17-int).
    String goKey = Reader.ident(gid("u", "W17W", "go")).key();
    String bKey = Reader.ident(lid("b", 0)).key();
    String xKey = Reader.ident(lid("x", 0)).key();
    check("w17-whnf-fact", ImportDirectLowering.isProvablyWhnf(parsed23, goKey), "go not WHNF");
    check("w17-whnf-case", ImportDirectLowering.isProvablyWhnf(parsed23, bKey),
        "case binder not WHNF");
    check("w17-whnf-formal", !ImportDirectLowering.isProvablyWhnf(parsed23, xKey),
        "formal x claimed WHNF");
    // W17-int: 2.2-draft callers are live too (intra-module propagation,
    // no frontend facts on 2.2), so the evaluated case binder is WHNF.
    check("w17-whnf-gated", ImportDirectLowering.isProvablyWhnf(parsed22, bKey),
        "2.2 doc should elide via intra-module WHNF");
    Doc db = Reader.read(moduleBBytes());
    String sKey = Reader.ident(lid("s", 0)).key();
    check("w17-whnf-case-int", ImportDirectLowering.isProvablyWhnf(db, sKey),
        "int case binder not WHNF");
    // Emission: the scrutinee enter probe stays in every version (the formal
    // is genuinely unknown), while both Reader drafts drop the case
    // binder's redundant Thunk probe (W17-int live on 2.2 and 2.3).
    Admission a23 = new Admission(Map.of(parsed23.module(), parsed23));
    Map<String, Admission.Verdict> v23 = admitAll(a23, parsed23);
    Codegen cg23 = new Codegen(a23, parsed23, v23);
    byte[] bytes23 = cg23.compile();
    Admission a22 = new Admission(Map.of(parsed22.module(), parsed22));
    Map<String, Admission.Verdict> v22 = admitAll(a22, parsed22);
    Codegen cg22 = new Codegen(a22, parsed22, v22);
    byte[] bytes22 = cg22.compile();
    int probes23 = countThunkProbes(bytes23);
    int probes22 = countThunkProbes(bytes22);
    check("w17-whnf-kept", probes23 >= 1, "scrutinee enter probe missing: " + probes23);
    check("w17-whnf-kept22", probes22 >= 1, "scrutinee enter probe missing: " + probes22);
    // Hand-built twin (same bindings, never through Reader) keeps the
    // legacy full probes: the baseline both Reader drafts must beat.
    Doc legacy22 = new Doc(parsed22.unit(), parsed22.module(), parsed22.requires(),
        parsed22.bindings(), parsed22.constructors(), parsed22.tycons(), parsed22.externals(),
        parsed22.iface());
    Admission aLegacy = new Admission(Map.of(legacy22.module(), legacy22));
    Map<String, Admission.Verdict> vLegacy = admitAll(aLegacy, legacy22);
    Codegen cgLegacy = new Codegen(aLegacy, legacy22, vLegacy);
    byte[] bytesLegacy = cgLegacy.compile();
    int probesLegacy = countThunkProbes(bytesLegacy);
    check("w17-whnf-legacy-baseline", probesLegacy > probes23,
        "legacy should keep more probes, legacy=" + probesLegacy + " 2.3=" + probes23);
    // The evaluated case binder's redundant Enter probes are gone in both
    // Reader drafts (the inlined fast path and the alt block), identically,
    // while the genuinely unknown scrutinee probe stays; exact results are
    // checked below. Stronger than the old 2.3-only elision: both drafts
    // elide vs the hand-built legacy baseline.
    check("w17-whnf-elided", probes23 == probes22 && probes22 < probesLegacy,
        "both drafts should elide identically vs legacy, 2.3=" + probes23 + " ["
            + probeBreakdown(bytes23) + "] 2.2=" + probes22 + " [" + probeBreakdown(bytes22)
            + "] legacy=" + probesLegacy + " [" + probeBreakdown(bytesLegacy) + "]");
    // Exactness: both evaluate the scrutinee constructor and return it (identity).
    ghcjvm.rts.Con conArg = ghcjvm.rts.Con.make(
        Info.constructor("W17W.U.MkU", 1, new byte[0]), new long[0], new Object[0]);
    Fiber f23 = runEntry(new Compiled(cg23, bytes23, new ArrayList<>(v23.values())), "W17W",
        "go", 1, List.of("lifted"), List.of("lifted"), new long[0], new Object[] {conArg});
    Fiber f22 = runEntry(new Compiled(cg22, bytes22, new ArrayList<>(v22.values())), "W17W",
        "go", 1, List.of("lifted"), List.of("lifted"), new long[0], new Object[] {conArg});
    check("w17-whnf-exact", f23.r[0] == conArg && f22.r[0] == conArg,
        "r23=" + f23.r[0] + " r22=" + f22.r[0]);
  }

  // ------------------------------------------------- D1: lazy data-alt fields

  /**
   * D1: a {@code data}-alternative field binder is a lazy closure, never
   * WHNF. {@code go = \thunkH nil -> case MkCons thunkH nil of
   * { b; MkCons h t -> h }} on 2.2-draft (no frontend facts, so only the
   * intra-module rule fires): {@code h} must stay out of the WHNF set, its
   * tail return must keep the {@code Thunk} probe, and entering it must
   * deliver the exact {@code Con} (no raw-{@code Thunk} publication, no
   * {@code ClassCastException}).
   */
  private static byte[] d1Doc() {
    Map<String, Object> scrut = m("args",
        List.of(varArg(lid("thunkH", 0)), varArg(lid("nil", 0))), "arg_reps", List.of(),
        "con", conId("u", "W17D", "MkCons"), "e", "con");
    Map<String, Object> alt = m("binders",
        List.of(localBinder("h", 0, List.of("lifted")), localBinder("t", 0, List.of("lifted"))),
        "con", m("c", "data", "con", conId("u", "W17D", "MkCons")),
        "rhs", app(lid("h", 0), List.of()));
    Map<String, Object> body = m(
        "alt_type", m("t", "alg", "tycon",
            m("entity", "tycon", "module", "W17D", "name", "D", "ns", "t", "unit", "u")),
        "alts", List.of(alt),
        "binder", localBinder("b", 0, List.of("lifted")),
        "e", "case",
        "scrut", scrut);
    Map<String, Object> go = bindEntry(topBinder("u", "W17D", "go", List.of("lifted")),
        closureRhs(
            List.of(localBinder("thunkH", 0, List.of("lifted")),
                localBinder("nil", 0, List.of("lifted"))),
            body, List.of("lifted")),
        null);
    List<Object> ctors = List.of(m("field_reps", List.of("lifted", "lifted"),
        "id", conId("u", "W17D", "MkCons"), "rep_arity", 2, "tag", 1,
        "tycon", m("entity", "tycon", "module", "W17D", "name", "D", "ns", "t", "unit", "u")));
    List<Object> tycons = List.of(m(
        "constructors", List.of(m("id", conId("u", "W17D", "MkCons"), "tag", 1)),
        "id", m("entity", "tycon", "module", "W17D", "name", "D", "ns", "t", "unit", "u")));
    return docBytes("2.2-draft", "jstg-2.2-draft", "u", "W17D", List.of(bindItem(List.of(go), false)),
        List.of(), List.of(), ctors, tycons);
  }

  /** D1: entered-counting thunk evaluating to a fixed {@code Con}. */
  public static final class D1Value extends Code {
    final Object value;
    int enters;
    private final Info self = Info.thunk(this, 0, "w17.d1thunk");

    D1Value(Object v) {
      value = v;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      enters++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void dataAltLazyField() throws Exception {
    byte[] doc = d1Doc();
    Boolean valid = validatorValid(doc);
    if (valid == null) {
      check("w17-d1-validator-present", false, "validator classes absent from -cp");
      return;
    }
    check("w17-d1-validator", valid, firstFinding(doc));
    Doc parsed = Reader.read(doc);
    // Predicate wiring: the lazy field binder is NOT WHNF (D1: pre-fix it
    // was), while the evaluated case binder still is and the thunk formal
    // never was.
    String hKey = Reader.ident(lid("h", 0)).key();
    String bKey = Reader.ident(lid("b", 0)).key();
    String thunkKey = Reader.ident(lid("thunkH", 0)).key();
    check("w17-d1-field-lazy", !ImportDirectLowering.isProvablyWhnf(parsed, hKey),
        "field h claimed WHNF");
    check("w17-d1-case-whnf", ImportDirectLowering.isProvablyWhnf(parsed, bKey),
        "case binder not WHNF");
    check("w17-d1-formal-lazy", !ImportDirectLowering.isProvablyWhnf(parsed, thunkKey),
        "thunk formal claimed WHNF");
    Admission admission = new Admission(Map.of(parsed.module(), parsed));
    Map<String, Admission.Verdict> verdicts = admitAll(admission, parsed);
    Codegen cg = new Codegen(admission, parsed, verdicts);
    byte[] bytes = cg.compile();
    // Bytecode probe: the tail field return keeps its Thunk/Enter probe
    // (pre-fix D1 elided it and returned the raw Thunk).
    int probes = countThunkProbes(bytes);
    check("w17-d1-probe-kept", probes >= 1,
        "tail field probe elided: " + probes + " [" + probeBreakdown(bytes) + "]");
    // End-to-end: h IS entered exactly once and delivers the exact Con.
    ghcjvm.rts.Con conU = ghcjvm.rts.Con.make(
        Info.constructor("W17D.D.MkU", 1, new byte[0]), new long[0], new Object[0]);
    ghcjvm.rts.Con conNil = ghcjvm.rts.Con.make(
        Info.constructor("W17D.D.MkNil", 2, new byte[0]), new long[0], new Object[0]);
    D1Value code = new D1Value(conU);
    ghcjvm.rts.Thunk thunk =
        new ghcjvm.rts.Thunk(code.entry(), new long[0], new Object[0]);
    Fiber f = runEntry(new Compiled(cg, bytes, new ArrayList<>(verdicts.values())), "W17D",
        "go", 2, List.of("lifted", "lifted"), List.of("lifted"), new long[0],
        new Object[] {thunk, conNil});
    check("w17-d1-entered", code.enters == 1, "enters=" + code.enters);
    check("w17-d1-exact", f.r[0] == conU, "r0=" + f.r[0]);
  }

  // ------------------------------------------------- HF3: multi-function local-binder collision

  /**
   * W17-HF3: two top-level functions sharing the local key for
   * ({@code v}, {@code ds}, 0) — ordinals reset per closure. {@code f1}
   * evaluates it as a case binder; {@code f2} takes it as a lazy formal.
   * The module-wide WHNF set must NOT poison it (pre-fix {@code f2} skipped
   * its {@code Thunk} probe and returned an un-entered {@code Thunk} via
   * {@code Abi.RETURN}: {@code ClassCastException} in the caller), while
   * {@code f1}'s intra-closure tail return still elides its redundant probe
   * via the per-closure slot-identity {@code knownWhnf} set.
   *
   * @param formal2 the formal name of {@code f2}: {@code "ds"} collides with
   *     {@code f1}'s case binder, anything else is the non-colliding control.
   */
  private static byte[] collisionDoc(String formal2) {
    // f1 takes u and cases on it, binding ds#0, with MkU -> ds#0.
    Map<String, Object> f1Body = m(
        "alt_type", m("t", "alg", "tycon",
            m("entity", "tycon", "module", "W17X", "name", "U", "ns", "t", "unit", "u")),
        "alts", List.of(m("binders", List.of(),
            "con", m("c", "data", "con", conId("u", "W17X", "MkU")),
            "rhs", app(lid("ds", 0), List.of()))),
        "binder", localBinder("ds", 0, List.of("lifted")),
        "e", "case",
        "scrut", app(lid("u", 0), List.of()));
    Map<String, Object> f1 = bindEntry(topBinder("u", "W17X", "f1", List.of("lifted")),
        closureRhs(List.of(localBinder("u", 0, List.of("lifted"))), f1Body, List.of("lifted")),
        null);
    // f2 is the identity on its formal <formal2>#0.
    Map<String, Object> f2 = bindEntry(topBinder("u", "W17X", "f2", List.of("lifted")),
        closureRhs(List.of(localBinder(formal2, 0, List.of("lifted"))),
            app(lid(formal2, 0), List.of()), List.of("lifted")),
        null);
    List<Object> ctors = List.of(m("field_reps", List.of(), "id", conId("u", "W17X", "MkU"),
        "rep_arity", 0, "tag", 1,
        "tycon", m("entity", "tycon", "module", "W17X", "name", "U", "ns", "t", "unit", "u")));
    List<Object> tycons = List.of(m(
        "constructors", List.of(m("id", conId("u", "W17X", "MkU"), "tag", 1)),
        "id", m("entity", "tycon", "module", "W17X", "name", "U", "ns", "t", "unit", "u")));
    // V5.1: a non-recursive group holds exactly one bind; the two functions
    // are sibling bind items of the same document (colliding keys intact).
    return docBytes("2.2-draft", "jstg-2.2-draft", "u", "W17X",
        List.of(bindItem(List.of(f1), false), bindItem(List.of(f2), false)), List.of(),
        List.of(), ctors, tycons);
  }

  private static void multiFunctionLocalBinderCollision() throws Exception {
    byte[] collide = collisionDoc("ds");
    byte[] control = collisionDoc("qq");
    Boolean valid = validatorValid(collide);
    if (valid == null) {
      check("w17-collision-validator-present", false, "validator classes absent from -cp");
      return;
    }
    check("w17-collision-validator", valid, firstFinding(collide));
    check("w17-collision-control-validator", Boolean.TRUE.equals(validatorValid(control)),
        firstFinding(control));
    Doc parsed = Reader.read(collide);
    Doc parsedControl = Reader.read(control);
    String ds0Key = Reader.ident(lid("ds", 0)).key();
    // Module-wide WHNF must NOT poison the colliding key: f2's lazy formal
    // shares it with f1's evaluated case binder.
    check("w17-collision-not-whnf", !ImportDirectLowering.isProvablyWhnf(parsed, ds0Key),
        "colliding ds#0 claimed WHNF");
    Admission admission = new Admission(Map.of(parsed.module(), parsed));
    Map<String, Admission.Verdict> verdicts = admitAll(admission, parsed);
    Codegen cg = new Codegen(admission, parsed, verdicts);
    byte[] bytes = cg.compile();
    Admission admissionControl = new Admission(Map.of(parsedControl.module(), parsedControl));
    Map<String, Admission.Verdict> verdictsControl = admitAll(admissionControl, parsedControl);
    Codegen cgControl = new Codegen(admissionControl, parsedControl, verdictsControl);
    byte[] bytesControl = cgControl.compile();
    // f1's intra-closure tail return still elides its redundant probe via
    // m.knownWhnf: identical probe counts to the non-colliding control.
    int probes = countThunkProbes(bytes);
    int probesControl = countThunkProbes(bytesControl);
    check("w17-collision-f1-elided", probes == probesControl && probes >= 1,
        "collide=" + probes + " [" + probeBreakdown(bytes) + "] control=" + probesControl
            + " [" + probeBreakdown(bytesControl) + "]");
    // End-to-end: f2 enters the un-entered Thunk exactly once and returns the
    // Con (pre-fix it returned the raw Thunk: ClassCastException on Con).
    ghcjvm.rts.Con conArg = ghcjvm.rts.Con.make(
        Info.constructor("W17X.U.MkU", 1, new byte[0]), new long[0], new Object[0]);
    D1Value code = new D1Value(conArg);
    ghcjvm.rts.Thunk thunk =
        new ghcjvm.rts.Thunk(code.entry(), new long[0], new Object[0]);
    Fiber f = runEntry(new Compiled(cg, bytes, new ArrayList<>(verdicts.values())), "W17X",
        "f2", 1, List.of("lifted"), List.of("lifted"), new long[0], new Object[] {thunk});
    check("w17-collision-entered", code.enters == 1, "enters=" + code.enters);
    boolean exact = false;
    String detail = "r0=" + f.r[0];
    try {
      ghcjvm.rts.Con got = (ghcjvm.rts.Con) f.r[0];
      exact = got == conArg;
      if (!exact) {
        detail = "wrong con: " + f.r[0];
      }
    } catch (ClassCastException e) {
      detail = "ClassCastException: " + e.getMessage();
    }
    check("w17-collision-exact", exact, detail);
    // f1 still evaluates its scrutinee and returns it.
    Fiber f1 = runEntry(new Compiled(cg, bytes, new ArrayList<>(verdicts.values())), "W17X",
        "f1", 1, List.of("lifted"), List.of("lifted"), new long[0], new Object[] {conArg});
    check("w17-collision-f1-exact", f1.r[0] == conArg, "r0=" + f1.r[0]);
  }

  private static void importBench() throws Throwable {
    TwoMods mods = compileTwo(moduleABytes(), moduleBBytes());
    Info addInfo =
        new Linker(filesOf(mods)).link("W17A", "addMul", 2, List.of("int", "int"), List.of("int"));
    java.lang.invoke.MethodHandles.Lookup lookup = java.lang.invoke.MethodHandles.lookup();
    java.lang.invoke.MethodType w2 = java.lang.invoke.MethodType.methodType(int.class,
        Fiber.class, long.class, long.class);
    java.lang.invoke.MethodHandle direct =
        ImportBootstrap.bootstrap(lookup, "runDirect", w2, "u", "W17A", "addMul", 2).getTarget();
    java.lang.invoke.MethodHandle legacy = lookup.findVirtual(Info.class, "invokeDirectW2", w2)
        .bindTo(addInfo);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    int warm = 50_000;
    int sink = 0;
    for (int i = 0; i < warm; i++) {
      sink += (int) direct.invokeExact(f, 6L, 7L);
      sink += (int) legacy.invokeExact(f, 6L, 7L);
    }
    // Best of three rounds each way; both legs do identical work (the
    // trampoline delegates to the same runDirect override), so the gap is
    // dispatch shaped plus noise.
    int n = 1_000_000;
    long directNs = Long.MAX_VALUE;
    long legacyNs = Long.MAX_VALUE;
    for (int round = 0; round < 3; round++) {
      long t0 = System.nanoTime();
      for (int i = 0; i < n; i++) {
        sink += (int) direct.invokeExact(f, 6L, 7L);
      }
      long roundDirect = System.nanoTime() - t0;
      long t1 = System.nanoTime();
      for (int i = 0; i < n; i++) {
        sink += (int) legacy.invokeExact(f, 6L, 7L);
      }
      long roundLegacy = System.nanoTime() - t1;
      if (roundDirect < directNs) {
        directNs = roundDirect;
      }
      if (roundLegacy < legacyNs) {
        legacyNs = roundLegacy;
      }
    }
    boolean exact = f.w[0] == 42L && sink != 0;
    System.out.println("w17-importbench direct=" + (directNs / n) + "ns invokeDirect="
        + (legacyNs / n) + "ns exact=" + exact);
    check("w17-bench-exact", exact, "w0=" + f.w[0]);
  }

  // ------------------------------------------------- fallback when not $direct

  /** A legacy {@code FUNCTION} entry with no {@code b<label>$direct} method. */
  public static final class LegacyAdd extends Code {
    @Override
    public int run(int label, Fiber f) {
      f.w[0] = f.w[0] + f.w[1];
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "w17.legacy", 2, 0, 0, 0);
    }
  }

  private static void importFallback() throws Throwable {
    java.lang.invoke.MethodHandles.Lookup lookup = java.lang.invoke.MethodHandles.lookup();
    java.lang.invoke.MethodType w2 =
        java.lang.invoke.MethodType.methodType(int.class, Fiber.class, long.class, long.class);
    // Non-$direct target: the site binds the Info.invokeDirect* trampoline.
    LegacyAdd legacy = new LegacyAdd();
    Info legacyInfo = legacy.info(0);
    check("w17-fallback-no-direct", legacyInfo.directEntry() == null, "unexpected $direct");
    ImportBootstrap.register("u", "W17F", "legacyAdd", legacyInfo);
    java.lang.invoke.CallSite trampoline =
        ImportBootstrap.bootstrap(lookup, "runDirect", w2, "u", "W17F", "legacyAdd", 2);
    check("w17-fallback-trampoline", trampoline instanceof java.lang.invoke.ConstantCallSite,
        trampoline.getClass().getSimpleName());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    int st = (int) trampoline.getTarget().invoke(f, 6L, 7L);
    check("w17-fallback-exact", st != Abi.FAULT && f.w[0] == 13L, "st=" + st + " w0=" + f.w[0]);
    // Lazily registered target: MutableCallSite relinks at most once.
    java.lang.invoke.CallSite lazy =
        ImportBootstrap.bootstrap(lookup, "runDirect", w2, "u", "W17F", "lazyAdd", 2);
    check("w17-lazy-mutable", lazy instanceof java.lang.invoke.MutableCallSite,
        lazy.getClass().getSimpleName());
    java.lang.invoke.MethodHandle before = lazy.getTarget();
    boolean refusedPre = false;
    try {
      Fiber f0 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      before.invoke(f0, 6L, 7L);
    } catch (IllegalStateException e) {
      refusedPre = String.valueOf(e).contains("not registered");
    }
    check("w17-lazy-pre-refuses", refusedPre, "pre-registration call did not refuse");
    LegacyAdd lazyCode = new LegacyAdd();
    ImportBootstrap.register("u", "W17F", "lazyAdd", lazyCode.info(0));
    Fiber f1 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    int st1 = (int) lazy.getTarget().invoke(f1, 6L, 7L);
    check("w17-lazy-exact", st1 != Abi.FAULT && f1.w[0] == 13L, "st=" + st1 + " w0=" + f1.w[0]);
    check("w17-lazy-frozen", lazy.getTarget() != before, "site never transitioned");
    Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    int st2 = (int) lazy.getTarget().invoke(f2, 20L, 22L);
    check("w17-lazy-stable", st2 != Abi.FAULT && f2.w[0] == 42L, "st=" + st2 + " w0=" + f2.w[0]);
    // A site for coordinates that never register refuses fail-closed.
    java.lang.invoke.CallSite missing =
        ImportBootstrap.bootstrap(lookup, "runDirect", w2, "u", "W17F", "nope", 2);
    boolean refusedMissing = false;
    try {
      Fiber f3 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      missing.getTarget().invoke(f3, 1L, 2L);
    } catch (IllegalStateException e) {
      refusedMissing = String.valueOf(e).contains("not registered");
    }
    check("w17-missing-refuses", refusedMissing, "missing target did not refuse");
    // Non-FUNCTION targets and lane mismatches refuse at link time.
    ImportBootstrap.register("u", "W17F", "thunk", Info.thunk(legacy, 0, "w17.thunk"));
    boolean thunkRefused = false;
    try {
      ImportBootstrap.bootstrap(lookup, "runDirect", w2, "u", "W17F", "thunk", 2);
    } catch (LinkageError e) {
      thunkRefused = String.valueOf(e).contains("REFUSED");
    }
    check("w17-thunk-refuses", thunkRefused, "thunk target linked");
    boolean laneRefused = false;
    try {
      java.lang.invoke.MethodType w1 = java.lang.invoke.MethodType.methodType(int.class,
          Fiber.class, long.class);
      ImportBootstrap.bootstrap(lookup, "runDirect", w1, "u", "W17F", "legacyAdd", 1);
    } catch (LinkageError e) {
      laneRefused = String.valueOf(e).contains("REFUSED");
    }
    check("w17-lane-refuses", laneRefused, "mismatched lanes linked");
  }




}
