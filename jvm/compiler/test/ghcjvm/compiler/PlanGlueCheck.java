// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.plan.Plan;
import ghcjvm.compiler.plan.PlanDecode;
import ghcjvm.compiler.plan.PlanRefused;
import ghcjvm.compiler.plan.PlanReplay;
import ghcjvm.compiler.plan.PlanVerify;
import ghcjvm.rts.Fiber;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.HexFormat;

/**
 * Checks for the plan sidecar/Codegen glue (ADR 0026): selection,
 * refusal, and the mechanical replay call.
 *
 * <p>Positive legs select a valid sidecar ({@code M.plan.json} next
 * to {@code M.jstg.json}) whose plan the admitted document binds to
 * exactly one worker, then replay the selected bytes through a
 * Class-File API {@code b0(Fiber)I} against a live {@link Fiber}:
 * {@code 21 -> w[0] == 42}, exit status {@code 2}. Negative legs
 * prove absent-only fallback (a present directory, broken symlink,
 * or unreadable state never counts as absence), stale-hash,
 * wrong-gate, missing/ambiguous binding, non-{@code b<label>}
 * method, and tampered-plan refusals, plus replay refusing input
 * that decodes but does not verify.
 *
 * <p>The exact entry-label equality ({@code b<label>} against the
 * admitted binding's block) is {@link Codegen}'s job and is proved
 * there; selection checks the {@code b<label>} shape only, and one
 * leg locks that boundary in.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * -cp <rts-classes> jvm/compiler/src/ghcjvm/compiler/plan/*.java
 * jvm/compiler/src/ghcjvm/compiler/PlanBridge.java
 * jvm/compiler/test/ghcjvm/compiler/PlanGlueCheck.java
 * && java -cp <classes>:<rts-classes> ghcjvm.compiler.PlanGlueCheck}.
 */
public final class PlanGlueCheck {
  private PlanGlueCheck() {}

  private static int checks;
  private static int failures;

  private static final String WORKER =
      "{\"module\":\"Main\",\"name\":\"wplus\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String METHOD = "{\"name\":\"%%M%%\",\"owner\":\"hs/main/Main\"}";
  private static final String LIMITS =
      "{\"max_instructions\":64,\"max_labels\":16,\"max_slots\":16}";
  private static final String RESERVED = "{\"cat\":1,\"role\":\"receiver\","
      + "\"slot\":0,\"type\":\"ref\"},{\"cat\":1,\"role\":\"fiber\","
      + "\"slot\":1,\"type\":\"ref\"}";
  private static final String SLOTS = "{\"cat\":2,\"start\":2,\"type\":\"long\"}";

  private static final String L0 =
      "{\"initialized\":[0,1],\"name\":\"L0\",\"op\":\"label\"}";
  private static final String GET =
      "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm/rts/Fiber\"}";
  private static final String A1 = "{\"op\":\"aload\",\"slot\":1}";
  private static final String LDC1 = "{\"op\":\"ldc_int\",\"value\":1}";
  private static final String LDC0 = "{\"op\":\"ldc_int\",\"value\":0}";
  private static final String LDC2 = "{\"op\":\"ldc_int\",\"value\":2}";
  private static final String ST2 = "{\"op\":\"lstore\",\"slot\":2}";
  private static final String LD2 = "{\"op\":\"lload\",\"slot\":2}";
  private static final String LINEAR = L0 + "," + A1 + "," + GET + "," + LDC1 + ","
      + "{\"op\":\"laload\"}," + ST2 + ","
      + LD2 + "," + LD2 + ",{\"op\":\"ladd\"}," + ST2 + ","
      + A1 + "," + GET + "," + LDC0 + ","
      + LD2 + ",{\"op\":\"lastore\"}," + LDC2 + ",{\"op\":\"ireturn\"}";

  private static final String BASE = "{"
      + "\"admission\":%%ADMISSION%%,"
      + "\"code\":[%%CODE%%],"
      + "\"descriptor\":\"(Lghcjvm/rts/Fiber;)I\","
      + "\"doc_sha256\":%%DOC%%,"
      + "\"limits\":" + LIMITS + ","
      + "\"method\":%%METHOD%%,"
      + "\"plan_schema\":1,"
      + "\"profile\":\"mplan-blockInt-v1\","
      + "\"regions\":[],"
      + "\"reserved\":[" + RESERVED + "],"
      + "\"slots\":[" + SLOTS + "],"
      + "\"source_meta\":{},"
      + "\"source_sha256\":%%SRC%%,"
      + "\"worker\":" + WORKER + "}";

  private static final String BINDING =
      "{\"binder\":{\"id\":{\"module\":\"Main\",\"name\":\"wplus\",\"ns\":\"v\",\"unit\":\"main\"}},"
          + "\"rhs\":{\"kind\":\"closure\"}}";
  private static final String GROUP =
      "{\"binds\":[" + BINDING + "],\"kind\":\"bind\",\"rec\":false}";
  private static final String DOC1 = "{\"bindings\":[" + GROUP + "]}";
  private static final String DOC0 = "{\"bindings\":[]}";
  private static final String DOC2 = "{\"bindings\":[" + GROUP + "," + GROUP + "]}";

  private static final String SRC =
      "\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\"";

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static String sha(byte[] bytes) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static String admission(String docHex) {
    return "{\"doc_sha256\":\"" + docHex + "\",\"gate\":\"native-plan-v1\","
        + "\"source_sha256\":" + SRC + ",\"worker\":" + WORKER + "}";
  }

  private static String plan(String docHex, String method) {
    return BASE.replace("%%ADMISSION%%", admission(docHex))
        .replace("%%CODE%%", LINEAR)
        .replace("%%DOC%%", "\"" + docHex + "\"")
        .replace("%%METHOD%%", METHOD.replace("%%M%%", method))
        .replace("%%SRC%%", SRC);
  }

  private static Path writeDoc(Path dir, String name, String json) throws Exception {
    Path doc = dir.resolve(name);
    Files.write(doc, json.getBytes(StandardCharsets.UTF_8));
    return doc;
  }

  private record DocCase(Path doc, byte[] bytes) {}

  /** Writes {@code base.jstg.json} plus its valid {@code base.plan.json}. */
  private static DocCase writeCase(Path dir, String base, String docJson, String method)
      throws Exception {
    Path doc = writeDoc(dir, base + ".jstg.json", docJson);
    byte[] bytes = Files.readAllBytes(doc);
    Files.write(PlanBridge.sidecarFor(doc),
        plan(sha(bytes), method).getBytes(StandardCharsets.UTF_8));
    return new DocCase(doc, bytes);
  }

  private static boolean refused(Path doc, byte[] docBytes) {
    try {
      PlanBridge.select(doc, docBytes);
    } catch (Codegen.Failure expected) {
      return true;
    }
    return false;
  }

  private static final class BytesLoader extends ClassLoader {
    BytesLoader() {
      super(PlanGlueCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  public static void main(String[] args) throws Exception {
    Path dir = Files.createTempDirectory("plan-glue-check");

    // Absent sidecar: the reference route (null), no behavior change.
    Path doc = writeDoc(dir, "M.jstg.json", DOC1);
    byte[] docBytes = Files.readAllBytes(doc);
    check("absent sidecar selects nothing",
        PlanBridge.select(doc, docBytes) == null);

    // Present-but-not-a-file states never count as absence.
    Path side = PlanBridge.sidecarFor(doc);
    Files.createDirectory(side);
    check("directory sidecar refuses", refused(doc, docBytes));
    Files.delete(side);
    Path target = dir.resolve("gone.plan.json");
    Files.createSymbolicLink(side, target);
    check("broken symlink sidecar refuses", refused(doc, docBytes));
    Files.delete(side);

    // Present-but-invalid sidecars fail loudly.
    Files.write(side, "not json".getBytes(StandardCharsets.UTF_8));
    check("garbage sidecar refuses", refused(doc, docBytes));
    String docHex = sha(docBytes);
    Files.write(side, plan("0".repeat(64), "b0").getBytes(StandardCharsets.UTF_8));
    check("stale doc hash refuses", refused(doc, docBytes));
    String staleGate = plan(docHex, "b0").replace("native-plan-v1", "native-plan-v0");
    Files.write(side, staleGate.getBytes(StandardCharsets.UTF_8));
    check("wrong gate refuses", refused(doc, docBytes));

    // Binding presence: exactly one admitted binding, no more, no less.
    // Each document carries its own sidecar with its own doc hash.
    DocCase empty = writeCase(dir, "E", DOC0, "b0");
    check("missing binding refuses", refused(empty.doc(), empty.bytes()));
    DocCase twice = writeCase(dir, "T", DOC2, "b0");
    check("ambiguous binding refuses", refused(twice.doc(), twice.bytes()));
    Files.write(side, plan(docHex, "b0").getBytes(StandardCharsets.UTF_8));

    // Method name shape: selection checks `b<label>` form only.
    Files.write(side, plan(docHex, "run").getBytes(StandardCharsets.UTF_8));
    check("non-b method refuses", refused(doc, docBytes));

    // Valid selection: bytes, identity, and shape round-trip.
    String good = plan(docHex, "b0");
    Files.write(side, good.getBytes(StandardCharsets.UTF_8));
    PlanBridge.Selected sel = PlanBridge.select(doc, docBytes);
    check("valid sidecar selects",
        sel != null
            && new String(sel.planBytes(), StandardCharsets.UTF_8).equals(good)
            && sel.docSha256().equals(docHex)
            && sel.plan().worker().name().equals("wplus")
            && sel.plan().method().name().equals("b0"));
    String other = plan(docHex, "b9");
    Files.write(side, other.getBytes(StandardCharsets.UTF_8));
    PlanBridge.Selected sel9 = PlanBridge.select(doc, docBytes);
    check("b9 shape selects (exact label is Codegen's job)",
        sel9 != null && sel9.plan().method().name().equals("b9"));

    // v1.4 gate acceptance (ADR 0028): a v1.4 plan for the same
    // binding selects, while a v1 plan carrying an FP op refuses.
    String v14 = good.replace("native-plan-v1", "native-plan-v1.4");
    Files.write(side, v14.getBytes(StandardCharsets.UTF_8));
    PlanBridge.Selected sel14 = PlanBridge.select(doc, docBytes);
    check("v1.4 gate selects",
        sel14 != null
            && Plan.GATE_V14.equals(sel14.plan().admission().gate())
            && sel14.plan().worker().name().equals("wplus"));
    String v1fp = good.replace("{\"op\":\"ladd\"}", "{\"op\":\"fadd\"}");
    Files.write(side, v1fp.getBytes(StandardCharsets.UTF_8));
    check("v1 fadd sidecar refuses", refused(doc, docBytes));
    Files.write(side, good.getBytes(StandardCharsets.UTF_8));

    // Target method context: owner AND name bind the emitted class.
    // A plan for another module's block refuses even with a right-shaped name.
    boolean ownerRefused = false;
    try {
      Codegen.checkPlanTarget(sel.plan(), "hs/main/Other", "b0");
    } catch (Codegen.Failure expected) {
      ownerRefused = true;
    }
    check("wrong owner refuses", ownerRefused);
    boolean labelRefused = false;
    try {
      Codegen.checkPlanTarget(sel.plan(), "hs/main/Main", "b9");
    } catch (Codegen.Failure expected) {
      labelRefused = true;
    }
    check("wrong label refuses", labelRefused);
    boolean contextOk = false;
    try {
      Codegen.checkPlanTarget(sel.plan(), "hs/main/Main", "b0");
      contextOk = true;
    } catch (Codegen.Failure unexpected) {
      contextOk = false;
    }
    check("exact context passes", contextOk);

    // Tampered plan bytes fail the select-time re-verification.
    String tampered = good.replace("\"slot\":0,\"type\":\"ref\"},{\"cat\":1",
        "\"slot\":9,\"type\":\"ref\"},{\"cat\":1");
    Files.write(side, tampered.getBytes(StandardCharsets.UTF_8));
    check("tampered reserved refuses", refused(doc, docBytes));

    // Mechanical replay call through the selected bytes.
    Files.write(side, good.getBytes(StandardCharsets.UTF_8));
    PlanBridge.Selected live = PlanBridge.select(doc, docBytes);
    Plan.PlanData plan = live.plan();
    PlanVerify.verify(plan);
    ClassDesc owner = ClassDesc.of("planglue.Echo");
    MethodTypeDesc mt =
        MethodTypeDesc.of(ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber"));
    byte[] bytes = ClassFile.of().build(owner, clb -> {
      clb.withMethodBody("<init>",
          MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC,
          cb -> {
            cb.aload(0);
            cb.invokespecial(ConstantDescs.CD_Object, "<init>",
                MethodTypeDesc.of(ConstantDescs.CD_void));
            cb.return_();
          });
      clb.withMethodBody("b0", mt, ClassFile.ACC_PRIVATE,
          cb -> PlanReplay.replay(cb, plan));
    });
    MethodModel parsed = ClassFile.of().parse(bytes)
        .methods().stream().filter(mm -> mm.methodName().stringValue().equals("b0"))
        .findFirst().orElseThrow();
    check("replay keeps b0 descriptor",
        parsed.methodTypeSymbol().descriptorString()
            .equals("(Lghcjvm/rts/Fiber;)I"));
    Class<?> cls = new BytesLoader().define(bytes);
    Object self = cls.getDeclaredConstructor().newInstance();
    Method entry = cls.getDeclaredMethod("b0", Fiber.class);
    entry.setAccessible(true);
    Fiber fiber = new Fiber(1L << 20, 1024, false);
    fiber.w[1] = 21L;
    Object rc = entry.invoke(self, fiber);
    check("replay runs 21+21 to w0 with status 2",
        Integer.valueOf(2).equals(rc) && fiber.w[0] == 42L);

    // Replay refuses input that decodes but does not verify.
    Plan.PlanData bad = PlanDecode.decode(tampered);
    boolean replayRefused = false;
    try {
      ClassFile.of().build(owner, clb -> clb.withMethodBody("bx", mt,
          ClassFile.ACC_PRIVATE, cb -> PlanReplay.replay(cb, bad)));
    } catch (PlanRefused expected) {
      replayRefused = true;
    }
    check("replay refuses unverified plan", replayRefused);

    if (failures > 0) {
      System.err.println("PLAN GLUE CHECKS FAILED: " + failures + " of " + checks);
      System.exit(1);
    }
    System.out.println("ALL PLAN GLUE CHECKS PASSED");
  }
}
