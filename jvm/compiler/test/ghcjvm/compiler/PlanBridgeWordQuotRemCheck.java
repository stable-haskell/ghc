// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler;

import ghcjvm.compiler.plan.Plan;
import ghcjvm.compiler.plan.PlanDecode;
import ghcjvm.compiler.plan.PlanVerify;
import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * Installed single-plan ingress regression for native-plan-v1.13.
 *
 * <p>Uses real Reader/Admission-valid synthetic JSTG and its actual SHA, not
 * captured GHC evidence. Decode/verify alone accepts both plans on the original
 * parent; PlanBridge.validateBytes must also select them. The retained parent
 * omits GATE_V113 from that bridge's allowlist and therefore fails here.
 * Collection eligibility and generated code execution are separate checks.
 *
 * <p>Future run against the normal prebuilt compiler/RTS test classpath:
 * {@code java -cp <testclasses>:<compiler>:<rts>
 * ghcjvm.compiler.PlanBridgeWordQuotRemCheck}. All execution is UNRUN.
 */
public final class PlanBridgeWordQuotRemCheck {
  private PlanBridgeWordQuotRemCheck() {}

  private static final Path SIDE = Path.of("Main.plan.json");
  private static final byte[] SOURCE =
      "synthetic Word quotient/remainder bridge fixture; NOT GHC capture\n"
          .getBytes(StandardCharsets.UTF_8);
  private static int checks;

  private static void check(String label, boolean ok) {
    if (!ok) throw new AssertionError(label);
    checks++;
  }

  private static byte[] utf8(String value) {
    return value.getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> worker(String name) {
    return Map.of("module", "Main", "name", name, "ns", "v", "unit", "main");
  }

  private static byte[] document(String name, String primitive) {
    var x = Map.of("entity", "binding", "name", "x", "ns", "v", "ord", 0);
    var y = Map.of("entity", "binding", "name", "y", "ns", "v", "ord", 1);
    Map<String, Object> id = new TreeMap<>(worker(name));
    id.put("entity", "binding");
    id.put("ord", 7);
    var binding = Map.of(
        "binder", Map.of("exported", false, "id", id, "reps", List.of("lifted")),
        "rhs", Map.of("args", List.of(Map.of("id", x, "reps", List.of("word")),
            Map.of("id", y, "reps", List.of("word"))),
            "body", Map.of("args", List.of(Map.of("var", x), Map.of("var", y)),
                "e", "op", "op", Map.of("k", "primop", "name", primitive),
                "result_reps", List.of("word")),
            "ccs", "dont-care", "free", List.of(), "kind", "closure",
            "type_reps", List.of("word"), "update", "reentrant"));
    Map<String, Object> top = new TreeMap<>();
    top.put("bindings", List.of(Map.of("binds", List.of(binding), "kind", "bind", "rec", false)));
    top.put("constructors", List.of());
    top.put("externals", List.of());
    top.put("format", "jstg");
    top.put("interface", Map.of("hash", "0".repeat(32), "imports", List.of()));
    top.put("module", Map.of("name", "Main", "unit", "main"));
    top.put("opt", "-O1");
    top.put("opt_flags", List.of());
    top.put("producer", Map.of("frontend", "synthetic PlanBridgeWordQuotRemCheck; NOT capture", "ghc", "9.14"));
    top.put("profile", Map.of("jstg_abi", "jstg-2.2-draft", "machine_model", "jvm64",
        "profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14", "word_bits", 64));
    top.put("requires", List.of());
    top.put("tycons", List.of());
    top.put("version", "2.2-draft");
    return utf8(Json.render(top));
  }

  private static Map<String, Object> op(String name) {
    return Map.of("op", name);
  }

  private static List<Object> code(String arithmetic) {
    var get = Map.of("descriptor", "[J", "name", "w", "op", "getfield", "owner", "ghcjvm/rts/Fiber");
    return List.of(Map.of("initialized", List.of(0, 1), "name", "entry", "op", "label"),
        Map.of("op", "aload", "slot", 1), get, Map.of("op", "ldc_int", "value", 0),
        op("laload"), Map.of("op", "lstore", "slot", 2),
        Map.of("op", "aload", "slot", 1), get, Map.of("op", "ldc_int", "value", 1),
        op("laload"), Map.of("op", "lstore", "slot", 4),
        Map.of("op", "lload", "slot", 2), Map.of("op", "lload", "slot", 4),
        op(arithmetic), Map.of("op", "lstore", "slot", 6),
        Map.of("op", "aload", "slot", 1), get, Map.of("op", "ldc_int", "value", 0),
        Map.of("op", "lload", "slot", 6), op("lastore"),
        Map.of("op", "ldc_int", "value", 2), op("ireturn"));
  }

  private static byte[] plan(byte[] doc, String name, String gate, String arithmetic)
      throws Codegen.Failure {
    String docHash = WorkerBridge.sha256Hex(doc);
    String sourceHash = WorkerBridge.sha256Hex(SOURCE);
    var identity = worker(name);
    Map<String, Object> p = new TreeMap<>();
    p.put("admission", Map.of("doc_sha256", docHash, "gate", gate,
        "source_sha256", sourceHash, "worker", identity));
    p.put("code", code(arithmetic));
    p.put("descriptor", "(Lghcjvm/rts/Fiber;)I");
    p.put("doc_sha256", docHash);
    p.put("limits", Map.of("max_instructions", 64, "max_labels", 16, "max_slots", 16));
    p.put("method", Map.of("name", "b0", "owner", "hs/main/Main"));
    p.put("plan_schema", 1);
    p.put("profile", "mplan-blockInt-v1");
    p.put("regions", List.of());
    p.put("reserved", List.of(Map.of("cat", 1, "role", "receiver", "slot", 0, "type", "ref"),
        Map.of("cat", 1, "role", "fiber", "slot", 1, "type", "ref")));
    p.put("slots", List.of(Map.of("cat", 2, "start", 2, "type", "long"),
        Map.of("cat", 2, "start", 4, "type", "long"), Map.of("cat", 2, "start", 6, "type", "long")));
    p.put("source_meta", Map.of());
    p.put("source_sha256", sourceHash);
    p.put("worker", identity);
    return utf8(Json.render(p));
  }

  private static void admittedDocument(byte[] bytes) throws Json.Refused {
    Jstg.Doc doc = Reader.read(bytes);
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Jstg.BindGroup group = (Jstg.BindGroup) doc.bindings().get(0);
    check("real document admitted", admission.admitBind(doc, group.binds().get(0)).refusal() == null);
  }

  private static void selected(byte[] doc, String name, String gate, String arithmetic)
      throws Codegen.Failure {
    byte[] raw = plan(doc, name, gate, arithmetic);
    Plan.PlanData decoded = PlanDecode.decode(new String(raw, StandardCharsets.UTF_8));
    PlanVerify.verify(decoded); // Establish validity independently of the bridge.
    PlanBridge.Selected result = PlanBridge.validateBytes(SIDE, raw, doc);
    check("selected gate and worker", result != null
        && result.plan().admission().gate().equals(gate)
        && result.plan().worker().name().equals(name));
    check("selected exact input bytes", Arrays.equals(result.planBytes(), raw)
        && Arrays.equals(result.docBytes(), doc));
    check("selected actual bindings", result.docSha256().equals(WorkerBridge.sha256Hex(doc))
        && result.sourceSha256().equals(WorkerBridge.sha256Hex(SOURCE)));
    check("selected exact typed plan", result.plan().equals(decoded)
        && result.plan().code().contains(new Plan.SimpleOp(arithmetic)));
  }

  private static void refused(byte[] raw, byte[] doc, String reason) {
    try {
      PlanBridge.validateBytes(SIDE, raw, doc);
      throw new AssertionError("expected typed bridge refusal: " + reason);
    } catch (Codegen.Failure expected) {
      check("exact bridge refusal attribution", expected.getMessage().startsWith(
          "method plan sidecar " + SIDE + " refused: ") && expected.getMessage().contains(reason));
    }
  }

  public static void main(String[] args) throws Exception {
    byte[] old = document("rawPlus", "plusWord#");
    admittedDocument(old);
    selected(old, "rawPlus", Plan.GATE, "ladd");
    for (String op : List.of("ludiv", "lurem")) {
      String name = op.equals("ludiv") ? "rawQuot" : "rawRem";
      String prim = op.equals("ludiv") ? "quotWord#" : "remWord#";
      byte[] doc = document(name, prim);
      admittedDocument(doc);
      selected(doc, name, Plan.GATE_V113, op);
      refused(plan(doc, name, Plan.GATE_V12, op), doc, "requires gate `" + Plan.GATE_V113 + "`");
      byte[] stale = document(name, "plusWord#");
      admittedDocument(stale);
      refused(plan(doc, name, Plan.GATE_V113, op), stale, "doc hash mismatch (stale sidecar)");
      refused(plan(doc, name + "Missing", Plan.GATE_V113, op), doc,
          "no binding main:Main:" + name + "Missing:v");
    }
    refused(plan(old, "rawPlus", "native-plan-v0", "ladd"), old, "admission.gate must be");
    System.out.println("Plan bridge Word quot/rem: " + checks + " controls passed");
  }
}
