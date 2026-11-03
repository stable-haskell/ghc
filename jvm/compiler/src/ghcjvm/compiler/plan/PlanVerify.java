// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Verifies every ADR 0026 contract rule on a decoded plan.
 *
 * <p>Checked here (fail-closed, whole-module refusal on any violation):
 * exact scalar bindings ({@code plan_schema}, profile, descriptor,
 * reserved, method owner/name); slot interval well-formedness
 * (declared types, cat widths, Haskell slots from 2, nonoverlap,
 * cat-2 upper-half occupancy); admission bindings; declared limits
 * within the v1 envelope and actual use within the declared limits;
 * single entry label; exactly one terminal {@code ireturn}; duplicate
 * or undefined labels; branch targets that are forward labels only;
 * reachability of every instruction; canonical bank templates
 * (byte-for-byte read/write/exit shapes, write index 0, sole v1 field
 * member); definite-init label states equal to the predecessor
 * intersection with an empty operand stack at every label; per-load
 * initialization and typing; reserved-slot immutability; and the
 * exit requirement that every reachable path stored the result word
 * to {@code w[0]} before the contract-fixed status; and the v1.4 FP
 * seam (ADR 0028: {@code FLOAT}/{@code DOUBLE} operand-stack types,
 * seven exact-gate dataflow arms, the {@code lload}/{@code l2i}/
 * {@code int_bits_to_float} conversion context, and the exact
 * float-return {@code i2l} template).
 *
 * <p>Java selects nothing: this class never interprets JSTG, chooses
 * opcodes, or allocates slots. It only accepts or refuses.
 */
public final class PlanVerify {
  private PlanVerify() {}

  /** Verifies a decoded plan; refuses the module whole on any violation. */
  public static void verify(Plan.PlanData plan) {
    if (plan == null) {
      throw new PlanRefused("null plan");
    }
    try {
      new Checker(plan).run();
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("verify internal refusal: " + e);
    }
  }

  private enum Kind { READ, WRITE }

  /**
   * Operand-stack computational types. {@code FLOAT} (category 1) and
   * {@code DOUBLE} (category 2) exist only on the operand stack under
   * the v1.4 gate (ADR 0028): there are no float/double locals, slots,
   * or banks, so no load/store arm ever produces them.
   */
  private enum Type { INT, LONG, REF, FLOAT, DOUBLE }

  private static final class State {
    final Set<Integer> init = new HashSet<>();
    final Deque<Type> stack = new ArrayDeque<>();
    boolean w0stored;
  }

  private static final class Checker {
    final Plan.PlanData plan;
    final List<Plan.Op> code;
    final Map<Integer, String> slotTypes = new HashMap<>();
    final Map<String, Integer> labelIndex = new HashMap<>();
    final Map<Integer, Kind> templateAt = new HashMap<>();
    final Set<Integer> templateInner = new HashSet<>();
    final Set<Integer> writeEnds = new HashSet<>();
    final State[] exits;

    Checker(Plan.PlanData plan) {
      this.plan = plan;
      this.code = plan.code();
      this.exits = new State[code.size()];
    }

    void run() {
      scalars();
      slots();
      limits();
      labelsAndBranches();
      templates();
      shifts();
      tailCalls();
      reachability();
      dataflow();
    }

    /**
     * v1.5 terminal template and resolved-target validation (accepted
     * ADR 0029 amendment). Mirrors the Haskell {@code
     * checkTailTerminal} plus {@code checkTargetBindings}: exactly one
     * {@code get_own_info}/{@code put_next} pair, the expanded
     * instruction cap, the complete 11-op canonical w0-write-plus-
     * transfer suffix, and the full target binding rules. Any other
     * gate carrying tail ops refuses, so manually-built plans cannot
     * bypass decode. Final Codegen resolution is additional required
     * defense, not a replacement.
     */
    void tailCalls() {
      String gate = plan.admission().gate();
      List<Plan.TailTarget> targets = new ArrayList<>();
      int puts = 0;
      for (Plan.Op op : code) {
        if (op instanceof Plan.GetOwnInfoOp get) {
          targets.add(get.target());
        } else if (op instanceof Plan.PutNextOp) {
          puts++;
        }
      }
      if (!Plan.GATE_V15.equals(gate)) {
        if (!targets.isEmpty() || puts != 0) {
          refuse("tail ops require gate `" + Plan.GATE_V15 + "`");
        }
        return;
      }
      if (targets.size() != 1) {
        refuse("v1.5 code has not exactly one get_own_info");
      }
      if (puts != 1) {
        refuse("v1.5 code has not exactly one put_next");
      }
      int expanded = code.size() + 2 * targets.size();
      if (expanded > Plan.LIMIT_MAX_INSTRUCTIONS) {
        refuse("code exceeds max_instructions with expanded tail ops");
      }
      if (expanded > plan.limits().maxInstructions()) {
        refuse("expanded tail code exceeds the declared max_instructions");
      }
      int n = code.size();
      boolean shape = n >= 11
          && code.get(n - 11) instanceof Plan.LoadOp a1
          && "aload".equals(a1.op()) && a1.slot() == 1
          && code.get(n - 10) instanceof Plan.GetFieldOp field
          && Plan.FIBER_OWNER.equals(field.owner())
          && Plan.FIBER_BANK.equals(field.name())
          && Plan.FIBER_BANK_DESC.equals(field.descriptor())
          && code.get(n - 9) instanceof Plan.LdcIntOp idx
          && idx.value() == 0
          && code.get(n - 8) instanceof Plan.LoadOp value
          && "lload".equals(value.op())
          && code.get(n - 7) instanceof Plan.SimpleOp store
          && "lastore".equals(store.op())
          && code.get(n - 6) instanceof Plan.LoadOp fiber
          && "aload".equals(fiber.op()) && fiber.slot() == 1
          && code.get(n - 5) instanceof Plan.LoadOp self
          && "aload".equals(self.op()) && self.slot() == 0
          && code.get(n - 4) instanceof Plan.GetOwnInfoOp
          && code.get(n - 3) instanceof Plan.PutNextOp
          && code.get(n - 2) instanceof Plan.LdcIntOp zero
          && zero.value() == 0
          && code.get(n - 1) instanceof Plan.IreturnOp;
      if (!shape) {
        refuse("v1.5 terminal template mismatch");
      }
      checkTailTarget(targets.get(0));
    }

    void checkTailTarget(Plan.TailTarget target) {
      Plan.TargetIdent id = target.identity();
      if (id.entity().isEmpty()
          || id.unit().isEmpty()
          || id.module().isEmpty()
          || id.name().isEmpty()
          || id.ns().isEmpty()) {
        refuse("tail target identity has an empty string");
      }
      if (target.method().owner().isEmpty()
          || target.method().name().isEmpty()
          || target.classEntry().isEmpty()) {
        refuse("tail target method or class entry has an empty string");
      }
      if (!"binding".equals(id.entity())) {
        refuse("tail target entity is not binding");
      }
      if (!"v".equals(id.ns())) {
        refuse("tail target ns is not v");
      }
      if (id.ord() != null && id.ord() < 0) {
        refuse("tail target ord out of int range");
      }
      if (!canonicalBank(target.method().name())) {
        refuse("tail target method is not a canonical b<label>");
      }
      if (!target.method().owner().equals(plan.method().owner())) {
        refuse("tail target owner differs from caller method owner");
      }
      if (!target.classEntry().equals(target.method().owner() + ".class")) {
        refuse("tail target class_entry is not owner.class");
      }
      if (!id.unit().equals(plan.worker().unit())
          || !id.module().equals(plan.worker().module())) {
        refuse("tail target unit/module differs from caller worker");
      }
      if (target.method().name().equals(plan.method().name())) {
        refuse("tail target method is the caller method");
      }
    }

    static boolean canonicalBank(String name) {
      if (name == null || name.length() < 2 || name.charAt(0) != 'b') {
        return false;
      }
      String digits = name.substring(1);
      if (digits.length() > 10) {
        return false;
      }
      for (int i = 0; i < digits.length(); i++) {
        char c = digits.charAt(i);
        if (c < '0' || c > '9') {
          return false;
        }
      }
      if (digits.length() > 1 && digits.charAt(0) == '0') {
        return false;
      }
      try {
        return Long.parseLong(digits) <= Integer.MAX_VALUE;
      } catch (NumberFormatException e) {
        return false;
      }
    }

    void refuse(String reason) {
      throw new PlanRefused(reason);
    }

    /**
     * Demands the v1.4 gate or its exact v1.5 inheritance for a typed
     * FP op (accepted ADR 0029 amendment: v1.5 carries the full v1.4
     * physical vocabulary plus the two fixed tail ops; caller-profile
     * FP refusal lives at the projector/adapter, not here).
     * Manually-built plans bypass decode, so every FP dataflow arm
     * enforces its own gate here in addition to the raw per-gate
     * vocabulary. Older gates still refuse with the unchanged message.
     */
    void requireV14(String op, String where) {
      if (!Plan.GATE_V14.equals(plan.admission().gate())
          && !Plan.GATE_V15.equals(plan.admission().gate())
          && !Plan.GATE_V16.equals(plan.admission().gate())
          && !Plan.GATE_V17.equals(plan.admission().gate())
          && !Plan.GATE_V18.equals(plan.admission().gate())
          && !Plan.GATE_V19.equals(plan.admission().gate())
          && !Plan.GATE_V110.equals(plan.admission().gate())) {
        refuse(op + " requires gate `" + Plan.GATE_V14 + "` at " + where);
      }
    }

    void requireV17(String op, String where) {
      if (!Plan.GATE_V17.equals(plan.admission().gate())
          && !Plan.GATE_V18.equals(plan.admission().gate())
          && !Plan.GATE_V19.equals(plan.admission().gate())
          && !Plan.GATE_V110.equals(plan.admission().gate())) {
        refuse(op + " requires gate `" + Plan.GATE_V17 + "` at " + where);
      }
    }

    void requireV18(String op, String where) {
      if (!Plan.GATE_V18.equals(plan.admission().gate())
          && !Plan.GATE_V19.equals(plan.admission().gate())
          && !Plan.GATE_V110.equals(plan.admission().gate())) {
        refuse(op + " requires gate `" + Plan.GATE_V18 + "` at " + where);
      }
    }

    void requireV19(String op, String where) {
      if (!Plan.GATE_V19.equals(plan.admission().gate())
          && !Plan.GATE_V110.equals(plan.admission().gate())) {
        refuse(op + " requires gate `" + Plan.GATE_V19 + "` at " + where);
      }
    }

    void requireV110(String op, String where) {
      if (!Plan.GATE_V110.equals(plan.admission().gate())) {
        refuse(op + " requires gate `" + Plan.GATE_V110 + "` at " + where);
      }
    }

    void requireV112(String op, String where) {
      if (!Plan.GATE_V112.equals(plan.admission().gate())) {
        refuse(op + " requires gate `" + Plan.GATE_V112 + "` at " + where);
      }
    }

    void requireV113(String op, String where) {
      if (!Plan.GATE_V113.equals(plan.admission().gate())) {
        refuse(op + " requires gate `" + Plan.GATE_V113 + "` at " + where);
      }
    }

    void requireV16(String op, String where) {
      if (!Plan.GATE_V16.equals(plan.admission().gate())
          && !Plan.GATE_V17.equals(plan.admission().gate())
          && !Plan.GATE_V18.equals(plan.admission().gate())
          && !Plan.GATE_V19.equals(plan.admission().gate())
          && !Plan.GATE_V110.equals(plan.admission().gate())) {
        refuse(op + " requires gate `" + Plan.GATE_V16 + "` at " + where);
      }
    }

    // ---- scalar bindings ----

    void scalars() {
      if (plan.planSchema() != Plan.PLAN_SCHEMA) {
        refuse("plan_schema must be 1");
      }
      if (!Plan.PROFILE.equals(plan.profile())) {
        refuse("profile must be `" + Plan.PROFILE + "`");
      }
      if (!Plan.DESCRIPTOR.equals(plan.descriptor())) {
        refuse("descriptor must be `" + Plan.DESCRIPTOR + "`");
      }
      List<Plan.ReservedSlot> reserved = plan.reserved();
      if (reserved.size() != 2
          || reserved.get(0).slot() != 0 || reserved.get(0).cat() != 1
          || !"ref".equals(reserved.get(0).type())
          || !"receiver".equals(reserved.get(0).role())
          || reserved.get(1).slot() != 1 || reserved.get(1).cat() != 1
          || !"ref".equals(reserved.get(1).type())
          || !"fiber".equals(reserved.get(1).role())) {
        refuse("reserved must equal the (Fiber)I receiver/fiber pair");
      }
      String expectedOwner = ghcjvm.rts.UnitPaths.modulePrefix(
          plan.worker().unit(), plan.worker().module());
      if (!expectedOwner.equals(plan.method().owner())) {
        refuse("method.owner must be `" + expectedOwner + "`");
      }
      String name = plan.method().name();
      if (name.length() < 2 || name.charAt(0) != 'b') {
        refuse("method.name must be `b<label>` for the block ABI");
      }
      for (int i = 1; i < name.length(); i++) {
        char c = name.charAt(i);
        boolean ok = c >= 'A' && c <= 'Z' || c >= 'a' && c <= 'z'
            || c >= '0' && c <= '9' || c == '_' || c == '$';
        if (!ok) {
          refuse("method.name must be `b<label>` for the block ABI");
        }
      }
      Plan.Admission admission = plan.admission();
      if (!admission.worker().equals(plan.worker())) {
        refuse("admission.worker must equal the plan worker identity");
      }
      if (!admission.docSha256().equals(plan.docSha256())) {
        refuse("admission.doc_sha256 must equal the plan binding");
      }
      if (!admission.sourceSha256().equals(plan.sourceSha256())) {
        refuse("admission.source_sha256 must equal the plan binding");
      }
      if (!Plan.GATE.equals(admission.gate())
          && !Plan.GATE_V11.equals(admission.gate())
          && !Plan.GATE_V12.equals(admission.gate())
          && !Plan.GATE_V13.equals(admission.gate())
          && !Plan.GATE_V14.equals(admission.gate())
          && !Plan.GATE_V15.equals(admission.gate())
          && !Plan.GATE_V16.equals(admission.gate())
          && !Plan.GATE_V17.equals(admission.gate())
          && !Plan.GATE_V18.equals(admission.gate())
          && !Plan.GATE_V19.equals(admission.gate())
          && !Plan.GATE_V110.equals(admission.gate())
          && !Plan.GATE_V112.equals(admission.gate())
          && !Plan.GATE_V113.equals(admission.gate())) {
        refuse("admission.gate must be `" + Plan.GATE + "`, `"
            + Plan.GATE_V11 + "`, `" + Plan.GATE_V12 + "`, `"
            + Plan.GATE_V13 + "`, `" + Plan.GATE_V14 + "`, `"
            + Plan.GATE_V15 + "`, `" + Plan.GATE_V16 + "`, `"
            + Plan.GATE_V17 + "`, `" + Plan.GATE_V18 + "`, `"
            + Plan.GATE_V19 + "`, `" + Plan.GATE_V110 + "`, `"
            + Plan.GATE_V112 + "`, or `" + Plan.GATE_V113 + "`");
      }
    }

    // ---- slot intervals ----

    void slots() {
      slotTypes.put(0, "ref");
      slotTypes.put(1, "ref");
      List<Plan.SlotRange> ranges = plan.slots();
      List<Plan.SlotRange> sorted = ranges.stream()
          .sorted((a, b) -> Integer.compare(a.start(), b.start())).toList();
      for (Plan.SlotRange r : ranges) {
        if (!"long".equals(r.type()) && !"int".equals(r.type())
            && !"ref".equals(r.type())) {
          refuse("slots type must be long, int, or ref");
        }
        int wantCat = "long".equals(r.type()) ? 2 : 1;
        if (r.cat() != wantCat) {
          refuse("slots cat must match width (long->2, int/ref->1)");
        }
        if (r.start() < 2) {
          refuse("Haskell slots start at 2 (0/1 are reserved)");
        }
        if (slotTypes.containsKey(r.start())) {
          refuse("slots overlap at start " + r.start());
        }
        slotTypes.put(r.start(), r.type());
      }
      int cursor = 2;
      for (Plan.SlotRange r : sorted) {
        if (r.start() < cursor) {
          refuse("slots intervals overlap at start " + r.start());
        }
        cursor = r.start() + r.cat();
      }
    }

    int occupancy() {
      int max = 2;
      for (Plan.SlotRange r : plan.slots()) {
        max = Math.max(max, r.start() + r.cat());
      }
      return max;
    }

    int labelCount() {
      int count = 0;
      for (Plan.Op op : code) {
        if (op instanceof Plan.LabelOp) {
          count++;
        }
      }
      return count;
    }

    // ---- limits ----

    void limits() {
      Plan.Limits declared = plan.limits();
      if (declared.maxSlots() > Plan.LIMIT_MAX_SLOTS
          || declared.maxInstructions() > Plan.LIMIT_MAX_INSTRUCTIONS
          || declared.maxLabels() > Plan.LIMIT_MAX_LABELS) {
        refuse("limits exceed the v1 envelope {16, 64, 16}");
      }
      if (occupancy() > declared.maxSlots()) {
        refuse("slot occupancy exceeds limits.max_slots");
      }
      if (code.size() > declared.maxInstructions()) {
        refuse("instruction count exceeds limits.max_instructions");
      }
      if (labelCount() > declared.maxLabels()) {
        refuse("label count exceeds limits.max_labels");
      }
    }

    // ---- labels and branches ----

    void labelsAndBranches() {
      if (code.isEmpty()) {
        refuse("code is empty; first instruction must be the entry label");
      }
      if (!(code.get(0) instanceof Plan.LabelOp)) {
        refuse("first instruction must be the single entry state");
      }
      int returns = 0;
      for (Plan.Op op : code) {
        if (op instanceof Plan.IreturnOp) {
          returns++;
        }
      }
      if (returns != 1 || !(code.get(code.size() - 1) instanceof Plan.IreturnOp)) {
        refuse("code must end with exactly one terminal ireturn");
      }
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof Plan.LabelOp label) {
          if (labelIndex.containsKey(label.name())) {
            refuse("duplicate label `" + label.name() + "`");
          }
          labelIndex.put(label.name(), i);
        }
      }
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof Plan.BranchOp branch) {
          Integer target = labelIndex.get(branch.target());
          if (target == null) {
            refuse("branch at index " + i + " targets undefined label `"
                + branch.target() + "`");
          }
          if (!(code.get(target) instanceof Plan.LabelOp)) {
            refuse("branch target must be a label");
          }
          if (target <= i) {
            refuse("backward branch at index " + i + " (forward DAG only)");
          }
        }
      }
      if (Plan.GATE_V15.equals(plan.admission().gate())) {
        if (code.size() >= 2
            && !(code.get(code.size() - 2) instanceof Plan.LdcIntOp exit
                && exit.value() == 0)) {
          refuse("v1.5 terminal exit must be `ldc_int 0; ireturn`");
        }
      } else if (code.size() >= 2
          && !(code.get(code.size() - 2) instanceof Plan.LdcIntOp exit
              && exit.value() == Plan.RETURN_STATUS)) {
        refuse("terminal exit must be `ldc_int 2; ireturn`");
      }
    }

    // ---- canonical bank templates ----

    void templates() {
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof Plan.LoadOp load
            && "aload".equals(load.op()) && load.slot() == 1
            && i + 1 < code.size()
            && code.get(i + 1) instanceof Plan.GetFieldOp field) {
          checkFieldMember(field);
          if (matchRead(i)) {
            templateAt.put(i, Kind.READ);
          } else if (matchWrite(i)) {
            templateAt.put(i, Kind.WRITE);
          } else {
            refuse("bank template mismatch at index " + i);
          }
        }
      }
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof Plan.GetFieldOp field) {
          checkFieldMember(field);
          if (!templateInner.contains(i)) {
            refuse("getfield outside a canonical bank template at index " + i);
          }
        }
        if (code.get(i) instanceof Plan.SimpleOp simple
            && ("laload".equals(simple.op()) || "lastore".equals(simple.op()))
            && !templateInner.contains(i)) {
          refuse(simple.op() + " outside a canonical bank template at index "
              + i);
        }
      }
    }

    void checkFieldMember(Plan.GetFieldOp field) {
      if (!Plan.FIBER_OWNER.equals(field.owner())
          || !Plan.FIBER_BANK.equals(field.name())
          || !Plan.FIBER_BANK_DESC.equals(field.descriptor())) {
        refuse("sole v1 field must be ghcjvm/rts/Fiber.w:[J");
      }
    }

    /** Read word: {@code aload 1; getfield; ldc_int i; laload; lstore d}. */
    boolean matchRead(int i) {
      if (i + 4 >= code.size()) {
        return false;
      }
      boolean shape = code.get(i + 2) instanceof Plan.LdcIntOp
          && code.get(i + 3) instanceof Plan.SimpleOp s3
          && "laload".equals(s3.op())
          && code.get(i + 4) instanceof Plan.StoreOp st
          && "lstore".equals(st.op());
      if (!shape) {
        return false;
      }
      templateInner.add(i + 1);
      templateInner.add(i + 3);
      return true;
    }

    /**
     * Shift-count guard (frozen v1.2 seam plus frozen v1.3 dynamic
     * seam): every {@code lshl}/{@code lshr}/{@code lushr} is
     * immediately preceded by its bounded count literal
     * ({@code ldc_int} 0..63, the shifted {@code LONG} below it), or —
     * under v1.3 only — by the adjacent {@code lload}/{@code l2i}
     * conversion pair. Every {@code l2i} anywhere must sit exactly
     * inside an {@code lload}/{@code l2i}/shift triple. The linear
     * predecessor check is sound because branches are label-only and
     * every label requires an empty operand stack: no control path
     * can arrive at a shift with stack values pushed elsewhere.
     * Out-of-range counts, missing counts, template breaks, and
     * label/branch splits between the count and the shift refuse.
     * Gate membership itself is enforced in {@link #scalars} and the
     * dataflow arms (older gates cannot carry {@code l2i} at all), so
     * this pass only constrains the count shape. Slot initialization
     * and {@code LONG}/{@code INT} typing ride the dataflow, which
     * refuses uninitialized loads and stack mismatches independently.
     */
    void shifts() {
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof Plan.SimpleOp simple
            && ("lshl".equals(simple.op()) || "lshr".equals(simple.op())
                || "lushr".equals(simple.op()))) {
          if (i == 0) {
            refuse("shift at index " + i
                + " without an immediately-preceding ldc_int 0..63 count");
          } else if (code.get(i - 1) instanceof Plan.LdcIntOp count) {
            if (count.value() < 0 || count.value() > 63) {
              refuse("shift at index " + i
                  + " without an immediately-preceding ldc_int 0..63 count");
            }
          } else if (code.get(i - 1) instanceof Plan.SimpleOp conv
              && "l2i".equals(conv.op())
              && i >= 2
              && code.get(i - 2) instanceof Plan.LoadOp load
              && "lload".equals(load.op())) {
            // v1.3 adjacent template; gate and typing enforced elsewhere.
          } else if (code.get(i - 1) instanceof Plan.SimpleOp broken
              && "l2i".equals(broken.op())) {
            refuse("shift at index " + i
                + " without an immediately-preceding ldc_int 0..63 count"
                + " or lload/l2i conversion");
          } else {
            refuse("shift at index " + i
                + " without an immediately-preceding ldc_int 0..63 count");
          }
        }
        if (code.get(i) instanceof Plan.SimpleOp conv
            && "l2i".equals(conv.op())) {
          boolean before =
              i >= 1 && code.get(i - 1) instanceof Plan.LoadOp load
                  && "lload".equals(load.op());
          boolean shiftAfter = i + 1 < code.size()
              && code.get(i + 1) instanceof Plan.SimpleOp next
              && ("lshl".equals(next.op()) || "lshr".equals(next.op())
                  || "lushr".equals(next.op()));
          // Frozen v1.4 conversion context (ADR 0028): the word lane
          // also feeds `int_bits_to_float` through the same adjacent
          // `lload`/`l2i` pair. Older gates keep the shift-only shape.
          boolean floatAfter =
              (Plan.GATE_V14.equals(plan.admission().gate())
                  || Plan.GATE_V15.equals(plan.admission().gate())
                  || Plan.GATE_V16.equals(plan.admission().gate())
                  || Plan.GATE_V17.equals(plan.admission().gate())
                  || Plan.GATE_V18.equals(plan.admission().gate())
                  || Plan.GATE_V19.equals(plan.admission().gate())
                  || Plan.GATE_V110.equals(plan.admission().gate()))
                  && i + 1 < code.size()
                  && code.get(i + 1) instanceof Plan.SimpleOp convNext
                  && "int_bits_to_float".equals(convNext.op());
          if (!before || !(shiftAfter || floatAfter)) {
            if (Plan.GATE_V14.equals(plan.admission().gate())
                || Plan.GATE_V15.equals(plan.admission().gate())
                || Plan.GATE_V16.equals(plan.admission().gate())
                || Plan.GATE_V17.equals(plan.admission().gate())
                || Plan.GATE_V18.equals(plan.admission().gate())
                || Plan.GATE_V19.equals(plan.admission().gate())
                || Plan.GATE_V110.equals(plan.admission().gate())) {
              refuse("`l2i` outside the adjacent lload/l2i/shift"
                  + " or lload/l2i/int_bits_to_float template at index "
                  + i);
            }
            refuse("`l2i` outside the adjacent lload/l2i/shift template"
                + " at index " + i);
          }
        }
        if (code.get(i) instanceof Plan.SimpleOp narrow
            && "i2l".equals(narrow.op())) {
          // Frozen v1.4 float-return context (ADR 0028): `i2l` is
          // allowed only in the exact zero-extending return sequence
          // `float_to_raw_int_bits, i2l, ldc_long 4294967295, land,
          // lstore`. Anything else — including a bare or reordered
          // conversion — refuses here, on every gate.
          boolean shape = (Plan.GATE_V14.equals(plan.admission().gate())
              || Plan.GATE_V15.equals(plan.admission().gate())
              || Plan.GATE_V16.equals(plan.admission().gate())
              || Plan.GATE_V17.equals(plan.admission().gate())
              || Plan.GATE_V18.equals(plan.admission().gate())
              || Plan.GATE_V19.equals(plan.admission().gate())
              || Plan.GATE_V110.equals(plan.admission().gate()))
              && i >= 1
              && code.get(i - 1) instanceof Plan.SimpleOp prev
              && "float_to_raw_int_bits".equals(prev.op())
              && i + 3 < code.size()
              && code.get(i + 1) instanceof Plan.LdcLongOp mask
              && mask.value() == 4294967295L
              && code.get(i + 2) instanceof Plan.SimpleOp and
              && "land".equals(and.op())
              && code.get(i + 3) instanceof Plan.StoreOp store
              && "lstore".equals(store.op());
          if (!shape) {
            refuse("`i2l` outside the adjacent float_to_raw_int_bits/i2l/"
                + "ldc_long 4294967295/land/lstore template at index "
                + i);
          }
        }
      }
    }

    /** Write word: {@code aload 1; getfield; ldc_int 0; lload s; lastore}. */
    boolean matchWrite(int i) {
      if (i + 4 >= code.size()) {
        return false;
      }
      boolean shape = code.get(i + 2) instanceof Plan.LdcIntOp zero
          && zero.value() == 0
          && code.get(i + 3) instanceof Plan.LoadOp ld
          && "lload".equals(ld.op())
          && code.get(i + 4) instanceof Plan.SimpleOp s4
          && "lastore".equals(s4.op());
      if (!shape) {
        return false;
      }
      templateInner.add(i + 1);
      templateInner.add(i + 4);
      writeEnds.add(i + 4);
      return true;
    }

    // ---- reachability (forward DAG: one ordered pass) ----

    boolean fallsThrough(Plan.Op op) {
      return !(op instanceof Plan.BranchOp branch && "goto".equals(branch.op()))
          && !(op instanceof Plan.IreturnOp);
    }

    void reachability() {
      boolean[] seen = new boolean[code.size()];
      seen[0] = true;
      for (int i = 0; i < code.size(); i++) {
        if (!seen[i]) {
          continue;
        }
        Plan.Op op = code.get(i);
        if (fallsThrough(op) && i + 1 < code.size()) {
          seen[i + 1] = true;
        }
        if (op instanceof Plan.BranchOp branch) {
          seen[labelIndex.get(branch.target())] = true;
        }
      }
      for (int i = 0; i < code.size(); i++) {
        if (!seen[i]) {
          refuse("unreachable instruction at index " + i);
        }
      }
    }

    // ---- definite-init + stack dataflow (forward: one ordered pass) ----

    void dataflow() {
      State cur = new State();
      cur.init.add(0);
      cur.init.add(1);
      for (int i = 0; i < code.size(); i++) {
        Plan.Op op = code.get(i);
        if (op instanceof Plan.LabelOp label) {
          cur = joinAt(i, label);
        } else {
          step(i, op, cur);
        }
        exits[i] = copy(cur);
      }
    }

    State joinAt(int index, Plan.LabelOp label) {
      State joined = new State();
      if (index == 0) {
        joined.init.add(0);
        joined.init.add(1);
        requireInit(label, joined.init);
        return joined;
      }
      boolean first = true;
      boolean w0 = true;
      for (int j = 0; j < index; j++) {
        if (!isPredecessor(j, index, label.name())) {
          continue;
        }
        State pred = exits[j];
        if (!pred.stack.isEmpty()) {
          refuse("nonempty operand stack at label `" + label.name() + "`");
        }
        if (first) {
          joined.init.addAll(pred.init);
          first = false;
        } else {
          joined.init.retainAll(pred.init);
        }
        w0 = w0 && pred.w0stored;
      }
      if (first) {
        refuse("label `" + label.name() + "` has no predecessor");
      }
      joined.w0stored = w0;
      requireInit(label, joined.init);
      return joined;
    }

    boolean isPredecessor(int from, int to, String labelName) {
      Plan.Op op = code.get(from);
      if (from == to - 1 && fallsThrough(op)) {
        return true;
      }
      return op instanceof Plan.BranchOp branch
          && branch.target().equals(labelName);
    }

    void requireInit(Plan.LabelOp label, Set<Integer> init) {
      Set<Integer> declared = new HashSet<>(label.initialized());
      if (!declared.equals(init)) {
        refuse("label `" + label.name()
            + "` initialized != predecessor intersection");
      }
    }

    void step(int index, Plan.Op op, State cur) {
      String where = "index " + index;
      if (op instanceof Plan.LoadOp load) {
        String type = slotTypes.get(load.slot());
        if (type == null) {
          refuse("load of undeclared slot at " + where);
        }
        if (!cur.init.contains(load.slot())) {
          refuse("load of uninitialized slot at " + where);
        }
        switch (load.op()) {
          case "aload" -> {
            if (!"ref".equals(type)) {
              refuse("aload of non-ref slot at " + where);
            }
            cur.stack.push(Type.REF);
          }
          case "lload" -> {
            if (!"long".equals(type)) {
              refuse("lload of non-long slot at " + where);
            }
            cur.stack.push(Type.LONG);
          }
          case "iload" -> {
            if (!"int".equals(type)) {
              refuse("iload of non-int slot at " + where);
            }
            cur.stack.push(Type.INT);
          }
          default -> refuse("unknown load at " + where);
        }
        return;
      }
      if (op instanceof Plan.StoreOp store) {
        String type = slotTypes.get(store.slot());
        if (type == null) {
          refuse("store to undeclared slot at " + where);
        }
        if (store.slot() == 0 || store.slot() == 1) {
          refuse("store to immutable reserved slot at " + where);
        }
        switch (store.op()) {
          case "lstore" -> {
            if (!"long".equals(type)) {
              refuse("lstore to non-long slot at " + where);
            }
            pop(cur, Type.LONG, where);
          }
          case "istore" -> {
            if (!"int".equals(type)) {
              refuse("istore to non-int slot at " + where);
            }
            pop(cur, Type.INT, where);
          }
          default -> refuse("unknown store at " + where);
        }
        cur.init.add(store.slot());
        return;
      }
      if (op instanceof Plan.LdcLongOp) {
        cur.stack.push(Type.LONG);
        return;
      }
      if (op instanceof Plan.LdcIntOp) {
        cur.stack.push(Type.INT);
        return;
      }
      if (op instanceof Plan.GetFieldOp) {
        pop(cur, Type.REF, where);
        cur.stack.push(Type.REF);
        return;
      }
      if (op instanceof Plan.SimpleOp simple) {
        switch (simple.op()) {
          case "laload" -> {
            pop(cur, Type.INT, where);
            pop(cur, Type.REF, where);
            cur.stack.push(Type.LONG);
          }
          case "lastore" -> {
            pop(cur, Type.LONG, where);
            pop(cur, Type.INT, where);
            pop(cur, Type.REF, where);
            if (writeEnds.contains(index)) {
              cur.w0stored = true;
            }
          }
          case "ladd", "lsub", "lmul" -> {
            pop(cur, Type.LONG, where);
            pop(cur, Type.LONG, where);
            cur.stack.push(Type.LONG);
          }
          case "land", "lor", "lxor" -> {
            if (!Plan.GATE_V11.equals(plan.admission().gate())
                && !Plan.GATE_V12.equals(plan.admission().gate())
                && !Plan.GATE_V13.equals(plan.admission().gate())
                && !Plan.GATE_V14.equals(plan.admission().gate())
                && !Plan.GATE_V15.equals(plan.admission().gate())
                && !Plan.GATE_V16.equals(plan.admission().gate())
                && !Plan.GATE_V17.equals(plan.admission().gate())
                && !Plan.GATE_V18.equals(plan.admission().gate())
                && !Plan.GATE_V19.equals(plan.admission().gate())
                && !Plan.GATE_V110.equals(plan.admission().gate())
                && !Plan.GATE_V112.equals(plan.admission().gate())
                && !Plan.GATE_V113.equals(plan.admission().gate())) {
              refuse("bitwise op requires gate `" + Plan.GATE_V11
                  + "`, `" + Plan.GATE_V12 + "`, or `" + Plan.GATE_V13
                  + "` at " + where);
            }
            pop(cur, Type.LONG, where);
            pop(cur, Type.LONG, where);
            cur.stack.push(Type.LONG);
          }
          case "lshl", "lshr", "lushr" -> {
            if (!Plan.GATE_V12.equals(plan.admission().gate())
                && !Plan.GATE_V13.equals(plan.admission().gate())
                && !Plan.GATE_V14.equals(plan.admission().gate())
                && !Plan.GATE_V15.equals(plan.admission().gate())
                && !Plan.GATE_V16.equals(plan.admission().gate())
                && !Plan.GATE_V17.equals(plan.admission().gate())
                && !Plan.GATE_V18.equals(plan.admission().gate())
                && !Plan.GATE_V19.equals(plan.admission().gate())
                && !Plan.GATE_V110.equals(plan.admission().gate())
                && !Plan.GATE_V112.equals(plan.admission().gate())
                && !Plan.GATE_V113.equals(plan.admission().gate())) {
              refuse("shift op requires gate `" + Plan.GATE_V12 + "` or `"
                  + Plan.GATE_V13 + "` at " + where);
            }
            pop(cur, Type.INT, where);
            pop(cur, Type.LONG, where);
            cur.stack.push(Type.LONG);
          }
          case "l2i" -> {
            if (!Plan.GATE_V13.equals(plan.admission().gate())
                && !Plan.GATE_V14.equals(plan.admission().gate())
                && !Plan.GATE_V15.equals(plan.admission().gate())
                && !Plan.GATE_V16.equals(plan.admission().gate())
                && !Plan.GATE_V17.equals(plan.admission().gate())
                && !Plan.GATE_V18.equals(plan.admission().gate())
                && !Plan.GATE_V19.equals(plan.admission().gate())
                && !Plan.GATE_V110.equals(plan.admission().gate())) {
              refuse("`l2i` requires gate `" + Plan.GATE_V13 + "` at "
                  + where);
            }
            pop(cur, Type.LONG, where);
            cur.stack.push(Type.INT);
          }
          case "int_bits_to_float" -> {
            requireV14("`int_bits_to_float`", where);
            pop(cur, Type.INT, where);
            cur.stack.push(Type.FLOAT);
          }
          case "float_to_raw_int_bits" -> {
            requireV14("`float_to_raw_int_bits`", where);
            pop(cur, Type.FLOAT, where);
            cur.stack.push(Type.INT);
          }
          case "long_bits_to_double" -> {
            requireV14("`long_bits_to_double`", where);
            pop(cur, Type.LONG, where);
            cur.stack.push(Type.DOUBLE);
          }
          case "double_to_raw_long_bits" -> {
            requireV14("`double_to_raw_long_bits`", where);
            pop(cur, Type.DOUBLE, where);
            cur.stack.push(Type.LONG);
          }
          case "fadd" -> {
            requireV14("`fadd`", where);
            pop(cur, Type.FLOAT, where);
            pop(cur, Type.FLOAT, where);
            cur.stack.push(Type.FLOAT);
          }
          case "dadd" -> {
            requireV14("`dadd`", where);
            pop(cur, Type.DOUBLE, where);
            pop(cur, Type.DOUBLE, where);
            cur.stack.push(Type.DOUBLE);
          }
          case "fmul" -> {
            requireV17("`fmul`", where);
            pop(cur, Type.FLOAT, where);
            pop(cur, Type.FLOAT, where);
            cur.stack.push(Type.FLOAT);
          }
          case "dmul" -> {
            requireV17("`dmul`", where);
            pop(cur, Type.DOUBLE, where);
            pop(cur, Type.DOUBLE, where);
            cur.stack.push(Type.DOUBLE);
          }
          case "fdiv" -> {
            requireV18("`fdiv`", where);
            pop(cur, Type.FLOAT, where);
            pop(cur, Type.FLOAT, where);
            cur.stack.push(Type.FLOAT);
          }
          case "ddiv" -> {
            requireV18("`ddiv`", where);
            pop(cur, Type.DOUBLE, where);
            pop(cur, Type.DOUBLE, where);
            cur.stack.push(Type.DOUBLE);
          }
          case "f2d" -> {
            requireV19("`f2d`", where);
            pop(cur, Type.FLOAT, where);
            cur.stack.push(Type.DOUBLE);
          }
          case "d2f" -> {
            requireV19("`d2f`", where);
            pop(cur, Type.DOUBLE, where);
            cur.stack.push(Type.FLOAT);
          }
          case "dsqrt" -> {
            requireV110("`dsqrt`", where);
            pop(cur, Type.DOUBLE, where);
            cur.stack.push(Type.DOUBLE);
          }
          case "lreverse" -> {
            requireV112("`lreverse`", where);
            pop(cur, Type.LONG, where);
            cur.stack.push(Type.LONG);
          }
          case "ludiv" -> {
            requireV113("`ludiv`", where);
            pop(cur, Type.LONG, where);
            pop(cur, Type.LONG, where);
            cur.stack.push(Type.LONG);
          }
          case "lurem" -> {
            requireV113("`lurem`", where);
            pop(cur, Type.LONG, where);
            pop(cur, Type.LONG, where);
            cur.stack.push(Type.LONG);
          }
          case "i2l" -> {
            requireV14("`i2l`", where);
            pop(cur, Type.INT, where);
            cur.stack.push(Type.LONG);
          }
          case "fcmpg" -> {
            requireV16("`fcmpg`", where);
            pop(cur, Type.FLOAT, where);
            pop(cur, Type.FLOAT, where);
            cur.stack.push(Type.INT);
          }
          case "fcmpl" -> {
            requireV16("`fcmpl`", where);
            pop(cur, Type.FLOAT, where);
            pop(cur, Type.FLOAT, where);
            cur.stack.push(Type.INT);
          }
          case "dcmpg" -> {
            requireV16("`dcmpg`", where);
            pop(cur, Type.DOUBLE, where);
            pop(cur, Type.DOUBLE, where);
            cur.stack.push(Type.INT);
          }
          case "dcmpl" -> {
            requireV16("`dcmpl`", where);
            pop(cur, Type.DOUBLE, where);
            pop(cur, Type.DOUBLE, where);
            cur.stack.push(Type.INT);
          }
          case "lcmp" -> {
            pop(cur, Type.LONG, where);
            pop(cur, Type.LONG, where);
            cur.stack.push(Type.INT);
          }
          default -> refuse("unknown op at " + where);
        }
        return;
      }
      if (op instanceof Plan.BranchOp branch) {
        if (!"goto".equals(branch.op())) {
          pop(cur, Type.INT, where);
        }
        return;
      }
      if (op instanceof Plan.IreturnOp) {
        if (cur.stack.size() != 1) {
          refuse("ireturn with dirty operand stack at " + where);
        }
        pop(cur, Type.INT, where);
        if (!cur.w0stored) {
          refuse("reachable exit without a w[0] result store");
        }
        return;
      }
      if (op instanceof Plan.GetOwnInfoOp) {
        // Consumes THIS Code and produces Info with Fiber retained
        // below: two refs stay two refs.
        Type[] top = cur.stack.toArray(new Type[0]);
        if (top.length < 2 || top[0] != Type.REF || top[1] != Type.REF) {
          refuse("get_own_info needs [Code, Fiber] refs at " + where);
        }
        return;
      }
      if (op instanceof Plan.PutNextOp) {
        pop(cur, Type.REF, where);
        pop(cur, Type.REF, where);
        return;
      }
      refuse("unknown op at " + where);
    }

    void pop(State cur, Type want, String where) {
      if (cur.stack.isEmpty()) {
        refuse("operand stack underflow at " + where);
      }
      if (cur.stack.pop() != want) {
        refuse("operand stack type mismatch at " + where);
      }
    }

    State copy(State from) {
      State to = new State();
      to.init.addAll(from.init);
      to.stack.addAll(from.stack);
      to.w0stored = from.w0stored;
      return to;
    }
  }
}
