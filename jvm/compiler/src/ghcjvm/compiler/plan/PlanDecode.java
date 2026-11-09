// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Decodes {@code META-INF/ghcjvm/method-plan.json} bytes to typed
 * {@link Plan} records.
 *
 * <p>Decode checks WIRE SHAPE only: exact keys per record (no extra keys
 * anywhere), canonical sorted-key order at every object, and value
 * encodings (integer ranges, canonical-int64 strings, sha hex, sorted
 * unique init sets). Every semantic contract rule — descriptor, reserved,
 * profile, and method binding, slot intervals, definite-init label
 * states, forward DAG, template replay, canonical order of execution,
 * admission bindings, limits use — lives in {@link PlanVerify}.
 *
 * <p>Fail-closed: any deviation throws {@link PlanRefused}; null, raw
 * cast, format, or index exceptions never escape.
 */
public final class PlanDecode {
  private PlanDecode() {}

  /** Maximum plan document size in bytes (v1 plans are tiny). */
  public static final int MAX_BYTES = 1 << 20;

  private static final Set<String> TOP_KEYS = Set.of(
      "plan_schema", "worker", "method", "source_sha256", "doc_sha256",
      "profile", "descriptor", "reserved", "slots", "code", "admission",
      "regions", "source_meta", "limits");
  private static final Set<String> WORKER_KEYS =
      Set.of("unit", "module", "name", "ns");
  private static final Set<String> METHOD_KEYS = Set.of("owner", "name");
  private static final Set<String> RESERVED_KEYS =
      Set.of("slot", "cat", "type", "role");
  private static final Set<String> SLOT_KEYS = Set.of("start", "cat", "type");
  private static final Set<String> ADMISSION_KEYS =
      Set.of("worker", "doc_sha256", "source_sha256", "gate");
  private static final Set<String> LIMITS_KEYS =
      Set.of("max_slots", "max_instructions", "max_labels");
  private static final Set<String> LOAD_KEYS = Set.of("op", "slot");
  private static final Set<String> LDC_LONG_KEYS = Set.of("op", "value");
  private static final Set<String> LDC_INT_KEYS = Set.of("op", "value");
  private static final Set<String> GETFIELD_KEYS =
      Set.of("op", "owner", "name", "descriptor");
  private static final Set<String> BARE_KEYS = Set.of("op");
  private static final Set<String> BRANCH_KEYS = Set.of("op", "target");
  private static final Set<String> TAIL_TARGET_KEYS = Set.of("op", "target");
  private static final Set<String> TAIL_KEYS =
      Set.of("identity", "method", "class_entry");
  private static final Set<String> TAIL_IDENT_KEYS =
      Set.of("entity", "unit", "module", "name", "ns");
  private static final Set<String> TAIL_IDENT_ORD_KEYS =
      Set.of("entity", "unit", "module", "name", "ns", "ord");
  private static final Set<String> TAIL_METHOD_KEYS = Set.of("owner", "name");
  private static final Set<String> LABEL_KEYS =
      Set.of("op", "name", "initialized");

  private static final Set<String> KNOWN_OPS = Set.of(
      "aload", "lload", "iload", "lstore", "istore", "ldc_long", "ldc_int",
      "getfield", "laload", "lastore", "ladd", "lsub", "lmul", "lcmp",
      "land", "lor", "lxor", "lshl", "lshr", "lushr", "l2i",
      "fadd", "dadd", "int_bits_to_float", "float_to_raw_int_bits",
      "long_bits_to_double", "double_to_raw_long_bits", "i2l",
      "fcmpg", "fcmpl", "dcmpg", "dcmpl", "fmul", "dmul", "fdiv", "ddiv",
      "f2d", "d2f", "dsqrt", "lreverse", "ludiv", "lurem",
      "ifeq", "iflt", "goto", "label", "ireturn", "get_own_info", "put_next");

  /**
   * Decodes one plan document; refuses every wire-shape deviation.
   *
   * @param json the exact {@code method-plan.json} document text
   * @return the typed plan (unchecked against contract rules)
   */
  public static Plan.PlanData decode(String json) {
    if (json == null) {
      throw new PlanRefused("null plan document");
    }
    if (json.getBytes(StandardCharsets.UTF_8).length > MAX_BYTES) {
      throw new PlanRefused("plan document exceeds " + MAX_BYTES + " bytes");
    }
    Object root;
    try {
      root = PlanJson.parse(json);
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("plan JSON unreadable: " + e);
    }
    try {
      return decodeRoot(obj(root, "plan"));
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("plan decode internal refusal: " + e);
    }
  }

  private static Plan.PlanData decodeRoot(Map<String, Object> root) {
    exactKeys(root, TOP_KEYS, "plan");
    int schema = intVal(root.get("plan_schema"), "plan.plan_schema");
    // D-098: plan_schema is non-negative (PlanFrame111.schemaInt precedent).
    if (schema < 0) {
      throw new PlanRefused("plan.plan_schema out of int range");
    }
    Plan.Worker worker = worker(obj(root.get("worker"), "plan.worker"), "plan.worker");
    Plan.MethodBind method =
        method(obj(root.get("method"), "plan.method"));
    String sourceSha = sha(root.get("source_sha256"), "plan.source_sha256");
    String docSha = sha(root.get("doc_sha256"), "plan.doc_sha256");
    String profile = str(root.get("profile"), "plan.profile");
    String descriptor = str(root.get("descriptor"), "plan.descriptor");
    List<Plan.ReservedSlot> reserved =
        reserved(arr(root.get("reserved"), "plan.reserved"));
    List<Plan.SlotRange> slots = slots(arr(root.get("slots"), "plan.slots"));
    List<Plan.Op> code = code(arr(root.get("code"), "plan.code"));
    Plan.Admission admission =
        admission(obj(root.get("admission"), "plan.admission"));
    gateOps(code, admission.gate());
    List<Object> regions = arr(root.get("regions"), "plan.regions");
    if (!regions.isEmpty()) {
      throw new PlanRefused("plan.regions must be [] in v1");
    }
    Map<String, Object> meta = obj(root.get("source_meta"), "plan.source_meta");
    exactKeys(meta, Set.of(), "plan.source_meta");
    Plan.Limits limits = limits(obj(root.get("limits"), "plan.limits"));
    return new Plan.PlanData(schema, worker, method, sourceSha, docSha,
        profile, descriptor, reserved, slots, code, admission, limits);
  }

  /**
   * Per-gate raw opcode vocabulary (accepted ADR26 amendment plus the
   * frozen v1.2 shift seam, the frozen v1.3 dynamic-count seam, and
   * the frozen v1.4 FP seam): the v1.1 bitwise ops decode only under
   * the exact v1.1, v1.2, v1.3, or v1.4 gate, the v1.2 shift ops only
   * under the exact v1.2, v1.3, or v1.4 gate, {@code l2i} only under
   * the exact v1.3 or v1.4 gate (with an explicit refusal naming it,
   * never the global known-ops set alone), and the seven v1.4 FP ops
   * only under the exact v1.4 gate. Any older or unknown gate
   * carrying {@code l2i} refuses here; older gates carrying the
   * shift/bit/FP families refuse in the historical unknown-op class;
   * unknown gates with old ops still decode structurally (their
   * refusal stays at validation, preserving existing fixtures).
   * Typed verification independently rejects older gates carrying
   * newer ops for manually-built plans that bypass decode.
   */
  private static void gateOps(List<Plan.Op> code, String gate) {
    if (Plan.GATE_V110.equals(gate)) {
      rejectTailOps(code);
      rejectReverseOps(code);
      rejectQuotRemOps(code);
      return;
    }
    if (Plan.GATE_V19.equals(gate)) {
      rejectTailOps(code);
      rejectSqrtOps(code);
      rejectReverseOps(code);
      rejectQuotRemOps(code);
      return;
    }
    if (Plan.GATE_V18.equals(gate)) {
      rejectTailOps(code);
      rejectSqrtOps(code);
      rejectF2dOps(code);
      rejectReverseOps(code);
      rejectQuotRemOps(code);
      return;
    }
    if (Plan.GATE_V17.equals(gate)) {
      rejectTailOps(code);
      rejectSqrtOps(code);
      rejectDivOps(code);
      rejectF2dOps(code);
      rejectReverseOps(code);
      rejectQuotRemOps(code);
      return;
    }
    if (Plan.GATE_V16.equals(gate)) {
      rejectTailOps(code);
      rejectSqrtOps(code);
      rejectMulOps(code);
      rejectDivOps(code);
      rejectF2dOps(code);
      rejectReverseOps(code);
      rejectQuotRemOps(code);
      return;
    }
    if (Plan.GATE_V15.equals(gate)) {
      rejectCmpOps(code);
      rejectSqrtOps(code);
      rejectMulOps(code);
      rejectDivOps(code);
      rejectF2dOps(code);
      rejectReverseOps(code);
      rejectQuotRemOps(code);
      return;
    }
    if (Plan.GATE_V113.equals(gate)) {
      rejectTailOps(code);
      rejectCmpOps(code);
      rejectSqrtOps(code);
      rejectMulOps(code);
      rejectDivOps(code);
      rejectF2dOps(code);
      rejectReverseOps(code);
      for (int i = 0; i < code.size(); i++) {
        if (!(code.get(i) instanceof Plan.SimpleOp simple)) {
          continue;
        }
        if (isFp(simple.op())) {
          throw new PlanRefused(
              "plan.code[" + i + "] unknown op `" + simple.op() + "`");
        }
        if (isL2i(simple.op())) {
          throw new PlanRefused(
              "plan.code[" + i + "] `l2i` requires gate `"
                  + Plan.GATE_V13 + "`");
        }
      }
      return;
    }
    if (Plan.GATE_V112.equals(gate)) {
      rejectTailOps(code);
      rejectCmpOps(code);
      rejectSqrtOps(code);
      rejectMulOps(code);
      rejectDivOps(code);
      rejectF2dOps(code);
      rejectQuotRemOps(code);
      for (int i = 0; i < code.size(); i++) {
        if (!(code.get(i) instanceof Plan.SimpleOp simple)) {
          continue;
        }
        if (isFp(simple.op())) {
          throw new PlanRefused(
              "plan.code[" + i + "] unknown op `" + simple.op() + "`");
        }
        if (isL2i(simple.op())) {
          throw new PlanRefused(
              "plan.code[" + i + "] `l2i` requires gate `"
                  + Plan.GATE_V13 + "`");
        }
      }
      return;
    }
    rejectTailOps(code);
    rejectCmpOps(code);
    rejectSqrtOps(code);
    rejectMulOps(code);
    rejectDivOps(code);
    rejectF2dOps(code);
    rejectReverseOps(code);
    rejectQuotRemOps(code);
    if (Plan.GATE_V14.equals(gate)) {
      return;
    }
    if (Plan.GATE_V13.equals(gate)) {
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof Plan.SimpleOp simple
            && isFp(simple.op())) {
          throw new PlanRefused(
              "plan.code[" + i + "] unknown op `" + simple.op() + "`");
        }
      }
      return;
    }
    boolean bitOk = Plan.GATE_V11.equals(gate) || Plan.GATE_V12.equals(gate);
    boolean shiftOk = Plan.GATE_V12.equals(gate);
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof Plan.SimpleOp simple)) {
        continue;
      }
      if (isFp(simple.op())) {
        throw new PlanRefused(
            "plan.code[" + i + "] unknown op `" + simple.op() + "`");
      }
      if (isL2i(simple.op())) {
        throw new PlanRefused(
            "plan.code[" + i + "] `l2i` requires gate `"
                + Plan.GATE_V13 + "`");
      }
      if ((isShift(simple.op()) && !shiftOk)
          || (!bitOk && isBit(simple.op()))) {
        throw new PlanRefused(
            "plan.code[" + i + "] unknown op `" + simple.op() + "`");
      }
    }
  }

  private static void rejectTailOps(List<Plan.Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof Plan.GetOwnInfoOp) {
        throw new PlanRefused("plan.code[" + i + "] `get_own_info` requires gate `"
            + Plan.GATE_V15 + "`");
      }
      if (code.get(i) instanceof Plan.PutNextOp) {
        throw new PlanRefused("plan.code[" + i + "] `put_next` requires gate `"
            + Plan.GATE_V15 + "`");
      }
    }
  }

  private static boolean isFp(String op) {
    return isFloat(op) || isDouble(op) || isI2L(op);
  }

  private static boolean isFloat(String op) {
    return "fadd".equals(op) || "int_bits_to_float".equals(op)
        || "float_to_raw_int_bits".equals(op) || "fmul".equals(op)
        || "fdiv".equals(op) || "f2d".equals(op);
  }

  private static boolean isDouble(String op) {
    return "dadd".equals(op) || "long_bits_to_double".equals(op)
        || "double_to_raw_long_bits".equals(op) || "dmul".equals(op)
        || "ddiv".equals(op) || "d2f".equals(op) || "dsqrt".equals(op);
  }

  private static void rejectSqrtOps(List<Plan.Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof Plan.SimpleOp simple && isSqrt(simple.op())) {
        throw new PlanRefused("plan.code[" + i + "] `" + simple.op() + "` requires gate `"
            + Plan.GATE_V110 + "`");
      }
    }
  }

  private static boolean isReverse(String op) {
    return "lreverse".equals(op);
  }

  private static void rejectReverseOps(List<Plan.Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof Plan.SimpleOp simple && isReverse(simple.op())) {
        throw new PlanRefused("plan.code[" + i + "] `" + simple.op() + "` requires gate `"
            + Plan.GATE_V112 + "`");
      }
    }
  }

  private static boolean isQuotRem(String op) {
    return "ludiv".equals(op) || "lurem".equals(op);
  }

  private static void rejectQuotRemOps(List<Plan.Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof Plan.SimpleOp simple && isQuotRem(simple.op())) {
        throw new PlanRefused("plan.code[" + i + "] `" + simple.op() + "` requires gate `"
            + Plan.GATE_V113 + "`");
      }
    }
  }

  private static boolean isSqrt(String op) {
    return "dsqrt".equals(op);
  }

  private static void rejectDivOps(List<Plan.Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof Plan.SimpleOp simple && isDiv(simple.op())) {
        throw new PlanRefused("plan.code[" + i + "] `" + simple.op() + "` requires gate `"
            + Plan.GATE_V18 + "`");
      }
    }
  }

  private static boolean isDiv(String op) {
    return "fdiv".equals(op) || "ddiv".equals(op);
  }

  private static void rejectF2dOps(List<Plan.Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof Plan.SimpleOp simple && isF2d(simple.op())) {
        throw new PlanRefused("plan.code[" + i + "] `" + simple.op() + "` requires gate `"
            + Plan.GATE_V19 + "`");
      }
    }
  }

  private static boolean isF2d(String op) {
    return "f2d".equals(op) || "d2f".equals(op);
  }

  private static void rejectMulOps(List<Plan.Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof Plan.SimpleOp simple && isMul(simple.op())) {
        throw new PlanRefused("plan.code[" + i + "] `" + simple.op() + "` requires gate `"
            + Plan.GATE_V17 + "`");
      }
    }
  }

  private static boolean isMul(String op) {
    return "fmul".equals(op) || "dmul".equals(op);
  }

  private static boolean isI2L(String op) {
    return "i2l".equals(op);
  }

  private static boolean isBit(String op) {
    return "land".equals(op) || "lor".equals(op) || "lxor".equals(op);
  }

  private static boolean isShift(String op) {
    return "lshl".equals(op) || "lshr".equals(op) || "lushr".equals(op);
  }

  private static boolean isL2i(String op) {
    return "l2i".equals(op);
  }

  private static void rejectCmpOps(List<Plan.Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof Plan.SimpleOp simple && isCmp(simple.op())) {
        throw new PlanRefused("plan.code[" + i + "] `" + simple.op() + "` requires gate `"
            + Plan.GATE_V16 + "`");
      }
    }
  }

  private static boolean isCmp(String op) {
    return "fcmpg".equals(op) || "fcmpl".equals(op) || "dcmpg".equals(op) || "dcmpl".equals(op);
  }

  private static Plan.Worker worker(Map<String, Object> m, String what) {
    exactKeys(m, WORKER_KEYS, what);
    return new Plan.Worker(
        nonEmpty(str(m.get("unit"), what + ".unit"), what + ".unit"),
        nonEmpty(str(m.get("module"), what + ".module"), what + ".module"),
        nonEmpty(str(m.get("name"), what + ".name"), what + ".name"),
        nonEmpty(str(m.get("ns"), what + ".ns"), what + ".ns"));
  }

  private static Plan.MethodBind method(Map<String, Object> m) {
    exactKeys(m, METHOD_KEYS, "plan.method");
    return new Plan.MethodBind(
        nonEmpty(str(m.get("owner"), "plan.method.owner"), "plan.method.owner"),
        nonEmpty(str(m.get("name"), "plan.method.name"), "plan.method.name"));
  }

  private static Plan.TailTarget tailTarget(Map<String, Object> m, String where) {
    String what = where + ".target";
    exactKeys(m, TAIL_KEYS, what);
    return new Plan.TailTarget(
        targetIdent(obj(m.get("identity"), what + ".identity"), what),
        targetMethod(obj(m.get("method"), what + ".method"), what),
        nonEmpty(str(m.get("class_entry"), what + ".class_entry"),
            what + ".class_entry"));
  }

  private static Plan.TargetIdent targetIdent(Map<String, Object> m, String what) {
    String at = what + ".identity";
    if (m.containsKey("parent")) {
      throw new PlanRefused(at + " parent must be absent for ns=v");
    }
    if (m.containsKey("ord")) {
      exactKeys(m, TAIL_IDENT_ORD_KEYS, at);
    } else {
      exactKeys(m, TAIL_IDENT_KEYS, at);
    }
    String entity =
        nonEmpty(str(m.get("entity"), at + ".entity"), at + ".entity");
    String unit = nonEmpty(str(m.get("unit"), at + ".unit"), at + ".unit");
    String module =
        nonEmpty(str(m.get("module"), at + ".module"), at + ".module");
    String name = nonEmpty(str(m.get("name"), at + ".name"), at + ".name");
    String ns = nonEmpty(str(m.get("ns"), at + ".ns"), at + ".ns");
    if (!"binding".equals(entity)) {
      throw new PlanRefused(at + ".entity must be `binding`");
    }
    if (!"v".equals(ns)) {
      throw new PlanRefused(at + ".ns must be `v`");
    }
    Integer ord = null;
    if (m.containsKey("ord")) {
      long n = longVal(m.get("ord"), at + ".ord");
      if (n < 0 || n > Integer.MAX_VALUE) {
        throw new PlanRefused(at + ".ord out of int range");
      }
      ord = (int) n;
    }
    return new Plan.TargetIdent(entity, unit, module, name, ns, ord);
  }

  private static Plan.MethodBind targetMethod(Map<String, Object> m, String what) {
    String at = what + ".method";
    exactKeys(m, TAIL_METHOD_KEYS, at);
    return new Plan.MethodBind(
        nonEmpty(str(m.get("owner"), at + ".owner"), at + ".owner"),
        nonEmpty(str(m.get("name"), at + ".name"), at + ".name"));
  }

  private static List<Plan.ReservedSlot> reserved(List<Object> list) {
    List<Plan.ReservedSlot> out = new ArrayList<>();
    for (int i = 0; i < list.size(); i++) {
      Map<String, Object> m = obj(list.get(i), "plan.reserved[" + i + "]");
      exactKeys(m, RESERVED_KEYS, "plan.reserved[" + i + "]");
      out.add(new Plan.ReservedSlot(
          slotInt(m.get("slot"), "plan.reserved[" + i + "].slot"),
          slotInt(m.get("cat"), "plan.reserved[" + i + "].cat"),
          str(m.get("type"), "plan.reserved[" + i + "].type"),
          str(m.get("role"), "plan.reserved[" + i + "].role")));
    }
    return out;
  }

  private static List<Plan.SlotRange> slots(List<Object> list) {
    List<Plan.SlotRange> out = new ArrayList<>();
    for (int i = 0; i < list.size(); i++) {
      Map<String, Object> m = obj(list.get(i), "plan.slots[" + i + "]");
      exactKeys(m, SLOT_KEYS, "plan.slots[" + i + "]");
      out.add(new Plan.SlotRange(
          slotInt(m.get("start"), "plan.slots[" + i + "].start"),
          slotInt(m.get("cat"), "plan.slots[" + i + "].cat"),
          str(m.get("type"), "plan.slots[" + i + "].type")));
    }
    return out;
  }

  private static List<Plan.Op> code(List<Object> list) {
    List<Plan.Op> out = new ArrayList<>();
    for (int i = 0; i < list.size(); i++) {
      Map<String, Object> m = obj(list.get(i), "plan.code[" + i + "]");
      out.add(op(m, i));
    }
    return out;
  }

  private static Plan.Op op(Map<String, Object> m, int index) {
    String where = "plan.code[" + index + "]";
    Object rawOp = m.get("op");
    if (!(rawOp instanceof String name)) {
      throw new PlanRefused(where + ".op must be a string");
    }
    if (!KNOWN_OPS.contains(name)) {
      throw new PlanRefused(where + " unknown op `" + name + "`");
    }
    return switch (name) {
      case "aload", "lload", "iload" -> {
        exactKeys(m, LOAD_KEYS, where);
        yield new Plan.LoadOp(name,
            slotInt(m.get("slot"), where + ".slot"));
      }
      case "lstore", "istore" -> {
        exactKeys(m, LOAD_KEYS, where);
        yield new Plan.StoreOp(name,
            slotInt(m.get("slot"), where + ".slot"));
      }
      case "ldc_long" -> {
        exactKeys(m, LDC_LONG_KEYS, where);
        yield new Plan.LdcLongOp(canonicalInt64(
            str(m.get("value"), where + ".value"), where + ".value"));
      }
      case "ldc_int" -> {
        exactKeys(m, LDC_INT_KEYS, where);
        long v = longVal(m.get("value"), where + ".value");
        if (v < Integer.MIN_VALUE || v > Integer.MAX_VALUE) {
          throw new PlanRefused(where + ".value out of int32 range");
        }
        yield new Plan.LdcIntOp((int) v);
      }
      case "getfield" -> {
        exactKeys(m, GETFIELD_KEYS, where);
        yield new Plan.GetFieldOp(
            str(m.get("owner"), where + ".owner"),
            str(m.get("name"), where + ".name"),
            str(m.get("descriptor"), where + ".descriptor"));
      }
      case "laload", "lastore", "ladd", "lsub", "lmul", "lcmp",
          "land", "lor", "lxor", "lshl", "lshr", "lushr", "l2i",
          "fadd", "dadd", "int_bits_to_float", "float_to_raw_int_bits",
          "long_bits_to_double", "double_to_raw_long_bits", "i2l",
          "fcmpg", "fcmpl", "dcmpg", "dcmpl", "fmul", "dmul", "fdiv", "ddiv",
          "f2d", "d2f", "dsqrt", "lreverse", "ludiv", "lurem" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new Plan.SimpleOp(name);
      }
      case "ifeq", "iflt", "goto" -> {
        exactKeys(m, BRANCH_KEYS, where);
        yield new Plan.BranchOp(name, nonEmpty(
            str(m.get("target"), where + ".target"), where + ".target"));
      }
      case "label" -> {
        exactKeys(m, LABEL_KEYS, where);
        yield new Plan.LabelOp(
            nonEmpty(str(m.get("name"), where + ".name"), where + ".name"),
            initSet(arr(m.get("initialized"), where + ".initialized"), where));
      }
      case "ireturn" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new Plan.IreturnOp();
      }
      case "get_own_info" -> {
        exactKeys(m, TAIL_TARGET_KEYS, where);
        yield new Plan.GetOwnInfoOp(
            tailTarget(obj(m.get("target"), where + ".target"), where));
      }
      case "put_next" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new Plan.PutNextOp();
      }
      default -> throw new PlanRefused(where + " unknown op `" + name + "`");
    };
  }

  private static List<Integer> initSet(List<Object> list, String where) {
    List<Integer> out = new ArrayList<>();
    long prev = Long.MIN_VALUE;
    boolean first = true;
    for (int i = 0; i < list.size(); i++) {
      long v = longVal(list.get(i), where + ".initialized[" + i + "]");
      if (v < 0 || v > Integer.MAX_VALUE) {
        throw new PlanRefused(where + ".initialized[" + i + "] out of range");
      }
      if (!first && v <= prev) {
        throw new PlanRefused(
            where + ".initialized must be sorted unique slot starts");
      }
      first = false;
      prev = v;
      out.add((int) v);
    }
    return out;
  }

  private static Plan.Admission admission(Map<String, Object> m) {
    exactKeys(m, ADMISSION_KEYS, "plan.admission");
    return new Plan.Admission(
        worker(obj(m.get("worker"), "plan.admission.worker"),
            "plan.admission.worker"),
        sha(m.get("doc_sha256"), "plan.admission.doc_sha256"),
        sha(m.get("source_sha256"), "plan.admission.source_sha256"),
        str(m.get("gate"), "plan.admission.gate"));
  }

  private static Plan.Limits limits(Map<String, Object> m) {
    exactKeys(m, LIMITS_KEYS, "plan.limits");
    long slots = longVal(m.get("max_slots"), "plan.limits.max_slots");
    long insns = longVal(m.get("max_instructions"), "plan.limits.max_instructions");
    long labels = longVal(m.get("max_labels"), "plan.limits.max_labels");
    if (slots < 0 || insns < 0 || labels < 0
        || slots > Integer.MAX_VALUE || insns > Integer.MAX_VALUE
        || labels > Integer.MAX_VALUE) {
      throw new PlanRefused("plan.limits values out of range");
    }
    return new Plan.Limits((int) slots, (int) insns, (int) labels);
  }

  // ---- scalar helpers ----

  private static void exactKeys(Map<String, Object> m, Set<String> keys,
      String what) {
    for (String key : m.keySet()) {
      if (!keys.contains(key)) {
        throw new PlanRefused(what + " has extra key `" + key + "`");
      }
    }
    for (String key : keys) {
      if (!m.containsKey(key)) {
        throw new PlanRefused(what + " is missing key `" + key + "`");
      }
    }
    String prev = null;
    for (String key : m.keySet()) {
      if (prev != null && key.compareTo(prev) <= 0) {
        throw new PlanRefused(
            what + " keys are not in canonical sorted order");
      }
      prev = key;
    }
  }

  private static Map<String, Object> obj(Object v, String what) {
    if (v instanceof Map<?, ?> map) {
      @SuppressWarnings("unchecked")
      Map<String, Object> typed = (Map<String, Object>) map;
      return typed;
    }
    throw new PlanRefused(what + " must be a JSON object");
  }

  private static List<Object> arr(Object v, String what) {
    if (v instanceof List<?> list) {
      @SuppressWarnings("unchecked")
      List<Object> typed = (List<Object>) list;
      return typed;
    }
    throw new PlanRefused(what + " must be a JSON array");
  }

  private static String str(Object v, String what) {
    if (v instanceof String text) {
      return text;
    }
    throw new PlanRefused(what + " must be a JSON string");
  }

  private static String nonEmpty(String text, String what) {
    if (text.isEmpty()) {
      throw new PlanRefused(what + " must be a nonempty string");
    }
    return text;
  }

  private static long longVal(Object v, String what) {
    if (v instanceof Long n) {
      return n;
    }
    throw new PlanRefused(what + " must be a JSON integer");
  }

  private static int intVal(Object v, String what) {
    // D-098: range-check before narrowing so 4294967297L cannot truncate to 1.
    long n = longVal(v, what);
    if (n < Integer.MIN_VALUE || n > Integer.MAX_VALUE) {
      throw new PlanRefused(what + " out of int range");
    }
    return (int) n;
  }

  private static int slotInt(Object v, String what) {
    long n = longVal(v, what);
    if (n < 0 || n > Integer.MAX_VALUE) {
      throw new PlanRefused(what + " out of slot range");
    }
    return (int) n;
  }

  // Lowercase only, matching WorkerBridge.isHex64 and the lowercase
  // alphabet WorkerBridge.sha256Hex emits.
  private static String sha(Object v, String what) {
    String text = str(v, what);
    if (text.length() != 64) {
      throw new PlanRefused(what + " must be 64 hex chars");
    }
    for (int i = 0; i < 64; i++) {
      char c = text.charAt(i);
      if (!((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))) {
        throw new PlanRefused(what + " must be 64 hex chars");
      }
    }
    return text;
  }

  /**
   * Canonical-int64 decimal string (LowerAddLiteral form): optional
   * minus, then {@code 0} or a nonzero leading digit, in long range.
   * Rejects {@code +1}, leading zeros, fractions, and overflow.
   */
  private static long canonicalInt64(String text, String what) {
    if (text.isEmpty()) {
      throw new PlanRefused(what + " must be a canonical int64 string");
    }
    int i = 0;
    if (text.charAt(0) == '-') {
      i = 1;
      if (text.length() == 1) {
        throw new PlanRefused(what + " must be a canonical int64 string");
      }
    }
    String digits = text.substring(i);
    if (digits.isEmpty()) {
      throw new PlanRefused(what + " must be a canonical int64 string");
    }
    if (digits.length() > 1 && digits.charAt(0) == '0') {
      throw new PlanRefused(what + " has a non-canonical leading zero");
    }
    for (int k = 0; k < digits.length(); k++) {
      if (!Character.isDigit(digits.charAt(k))) {
        throw new PlanRefused(what + " must be a canonical int64 string");
      }
    }
    try {
      return Long.parseLong(text);
    } catch (NumberFormatException e) {
      throw new PlanRefused(what + " overflows int64");
    }
  }
}
