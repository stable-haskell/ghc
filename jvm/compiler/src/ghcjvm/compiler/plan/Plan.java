// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * Typed whole-method plan v1 (ADR 0026): the Haskell-produced record the
 * Java adapter replays against the Class-File API.
 *
 * <p>This file owns the SHAPE only: exact contract constants and immutable
 * records. Wire parsing lives in {@link PlanDecode}, every contract rule in
 * {@link PlanVerify}, and API emission in {@link PlanReplay}. Nothing here
 * interprets JSTG, chooses opcodes, or allocates slots.
 */
public final class Plan {
  private Plan() {}

  /** Required {@code plan_schema} value. */
  public static final int PLAN_SCHEMA = 1;

  /** Required {@code profile} value (instance block ABI). */
  public static final String PROFILE = "mplan-blockInt-v1";

  /** Required method descriptor: instance {@code b<label>(Fiber)I}. */
  public static final String DESCRIPTOR = "(Lghcjvm/rts/Fiber;)I";

  /** Required admission gate literal. */
  public static final String GATE = "native-plan-v1";
  /**
   * Additive v1.1 wire-dialect tag (accepted ADR26 amendment): the v1
   * grammar plus {@code land}/{@code lor}/{@code lxor}. The v1
   * constant is frozen; old validated readers refuse v1.1 plans.
   */
  public static final String GATE_V11 = "native-plan-v1.1";
  /**
   * Additive v1.2 wire-dialect tag (frozen shift seam): the v1.1
   * grammar plus {@code lshl}/{@code lshr}/{@code lushr}, each
   * requiring an immediately-preceding {@code ldc_int} 0..63 count
   * ({@code LONG,INT->LONG}, no {@code l2i}, no dynamic count, no new
   * carrier). The v1 and v1.1 constants are frozen; older validated
   * readers refuse v1.2 plans.
   */
  public static final String GATE_V12 = "native-plan-v1.2";
  /**
   * Additive v1.3 wire-dialect tag (frozen dynamic-count shift seam):
   * the v1.2 grammar plus {@code l2i}, admitted ONLY inside the
   * adjacent {@code lload} (initialized {@code LONG}), {@code l2i},
   * shift triple, alongside the unchanged literal {@code ldc_int}
   * 0..63 count form. The v1, v1.1, and v1.2 constants are frozen;
   * older validated readers refuse v1.3 plans.
   */
  public static final String GATE_V13 = "native-plan-v1.3";
  /**
   * Additive v1.4 wire-dialect tag (frozen FP seam, ADR 0028): the v1.3
   * grammar plus {@code fadd}/{@code dadd}, the four raw-bit conversion
   * ops ({@code int_bits_to_float}, {@code float_to_raw_int_bits},
   * {@code long_bits_to_double}, {@code double_to_raw_long_bits}) and
   * {@code i2l}, each admitted only in its closed template. The v1
   * through v1.3 constants are frozen; older validated readers refuse
   * v1.4 plans.
   */
  public static final String GATE_V14 = "native-plan-v1.4";
  /**
   * Additive v1.5 wire-dialect tag (accepted ADR 0029 amendment): the
   * v1.4 grammar plus {@code get_own_info}/{@code put_next}, each
   * admitted only in the exact terminal template. The v1 through v1.4
   * constants are frozen; older validated readers refuse v1.5 plans.
   */
  public static final String GATE_V15 = "native-plan-v1.5";
  /**
   * Proposed v1.6 wire-dialect tag (frozen typed FP comparison contract
   * Goal29): the v1.4 grammar plus {@code fcmpg}/{@code fcmpl}/
   * {@code dcmpg}/{@code dcmpl}, each popping two same-lane stack values
   * and pushing one strand {@code int}. Tail-transfer stays v1.5-only;
   * gate adoption itself remains a later decision. Older readers refuse
   * v1.6 plans.
   */
  public static final String GATE_V16 = "native-plan-v1.6";
  /**
   * Additive v1.7 wire-dialect tag (multiply seam Goal29): the v1.6
   * grammar plus {@code fmul}/{@code dmul}, each popping two same-lane
   * stack values and pushing one same-lane value. Tail-transfer stays
   * v1.5-only; older validated readers refuse v1.7 plans.
   */
  public static final String GATE_V17 = "native-plan-v1.7";
  /**
   * Additive v1.8 wire-dialect tag (division seam Goal29): the v1.7
   * grammar plus {@code fdiv}/{@code ddiv}, each popping two same-lane
   * stack values and pushing one same-lane value. Tail-transfer stays
   * v1.5-only; older validated readers refuse v1.8 plans.
   */
  public static final String GATE_V18 = "native-plan-v1.8";
  /**
   * Additive v1.9 wire-dialect tag (conversion seam Goal29): the v1.8
   * grammar plus {@code f2d}/{@code d2f}, each popping one cross-lane
   * stack value and pushing one converted value. Tail-transfer stays
   * v1.5-only; older validated readers refuse v1.9 plans.
   */
  public static final String GATE_V19 = "native-plan-v1.9";
  /**
   * Additive v1.10 wire-dialect tag (sqrt seam Goal29): the v1.9
   * grammar plus {@code dsqrt}, popping one double stack value and
   * pushing one double value via one fixed {@code java.lang.Math.sqrt}
   * call. Tail-transfer stays v1.5-only; older validated readers
   * refuse v1.10 plans.
   */
  public static final String GATE_V110 = "native-plan-v1.10";

  /**
   * Additive v1.12 wire-dialect tag (reversal seam Goal29): the v1.2
   * WORD grammar plus the single fixed {@code lreverse} op, popping
   * one long stack value and pushing one long value via one fixed
   * {@code java.lang.Long.reverse} call. Older validated readers
   * refuse v1.12 plans.
   */
  public static final String GATE_V112 = "native-plan-v1.12";

  /**
   * Additive v1.13 wire-dialect tag (unsigned quot/rem seam Goal29):
   * the v1.2 WORD grammar plus ONLY the two fixed {@code ludiv} /
   * {@code lurem} ops, each popping two long stack values and pushing
   * one long value via one fixed {@code java.lang.Long.divideUnsigned}
   * / {@code java.lang.Long.remainderUnsigned} call. Older validated
   * readers refuse v1.13 plans.
   */
  public static final String GATE_V113 = "native-plan-v1.13";

  /**
   * Every admitted plan gate, oldest first: the single set shared by
   * {@link PlanVerify}, {@code PlanBridge.validateBytes}, and the
   * collection return-only profile. Extend admission in this one place.
   */
  public static final List<String> ALL_GATES = List.of(
      GATE, GATE_V11, GATE_V12, GATE_V13, GATE_V14, GATE_V15, GATE_V16,
      GATE_V17, GATE_V18, GATE_V19, GATE_V110, GATE_V112, GATE_V113);

  /** Set view of {@link #ALL_GATES} for admission checks. */
  public static final Set<String> ALL_GATE_SET = Set.copyOf(ALL_GATES);

  /**
   * Admission-gate refusal text shared by every gate check, built from
   * {@link #ALL_GATES} so extending the set updates every message.
   */
  public static String gateRefusal() {
    StringBuilder out = new StringBuilder("admission.gate must be ");
    for (int i = 0; i < ALL_GATES.size(); i++) {
      if (i != 0) {
        out.append(i == ALL_GATES.size() - 1 ? ", or " : ", ");
      }
      out.append('`').append(ALL_GATES.get(i)).append('`');
    }
    return out.toString();
  }

  /** Sole v1 field owner: {@code ghcjvm/rts/Fiber}. */
  public static final String FIBER_OWNER = "ghcjvm/rts/Fiber";

  /** Sole v1 field name: the word-lane bank. */
  public static final String FIBER_BANK = "w";

  /** Sole v1 field descriptor: {@code long[]}. */
  public static final String FIBER_BANK_DESC = "[J";

  /** Contract-fixed exit status ({@code Abi.RETURN}, never Java-chosen). */
  public static final int RETURN_STATUS = 2;

  /** V1 envelope caps for the declared {@code limits} record. */
  public static final int LIMIT_MAX_SLOTS = 16;

  /** V1 envelope cap for the declared {@code limits} record. */
  public static final int LIMIT_MAX_INSTRUCTIONS = 64;

  /** V1 envelope cap for the declared {@code limits} record. */
  public static final int LIMIT_MAX_LABELS = 16;

  /** Full worker identity {@code {unit, module, name, ns}}. */
  public record Worker(String unit, String module, String name, String ns) {
    /** Compact constructor canonicalizing null rejection. */
    public Worker {
      Objects.requireNonNull(unit, "worker.unit");
      Objects.requireNonNull(module, "worker.module");
      Objects.requireNonNull(name, "worker.name");
      Objects.requireNonNull(ns, "worker.ns");
    }
  }

  /** Emitted-method binding {@code {owner, name}}. */
  public record MethodBind(String owner, String name) {
    /** Compact constructor canonicalizing null rejection. */
    public MethodBind {
      Objects.requireNonNull(owner, "method.owner");
      Objects.requireNonNull(name, "method.name");
    }
  }

  /** One reserved-slot entry {@code {slot, cat, type, role}}. */
  public record ReservedSlot(int slot, int cat, String type, String role) {
    /** Compact constructor canonicalizing null rejection. */
    public ReservedSlot {
      Objects.requireNonNull(type, "reserved.type");
      Objects.requireNonNull(role, "reserved.role");
    }
  }

  /** One Haskell slot interval {@code {start, cat, type}}. */
  public record SlotRange(int start, int cat, String type) {
    /** Compact constructor canonicalizing null rejection. */
    public SlotRange {
      Objects.requireNonNull(type, "slots.type");
    }
  }

  /** Producer assertion {@code {worker, doc_sha256, source_sha256, gate}}. */
  public record Admission(
      Worker worker, String docSha256, String sourceSha256, String gate) {
    /** Compact constructor canonicalizing null rejection. */
    public Admission {
      Objects.requireNonNull(worker, "admission.worker");
      Objects.requireNonNull(docSha256, "admission.doc_sha256");
      Objects.requireNonNull(sourceSha256, "admission.source_sha256");
      Objects.requireNonNull(gate, "admission.gate");
    }
  }

  /** Declared bounds {@code {max_slots, max_instructions, max_labels}}. */
  public record Limits(int maxSlots, int maxInstructions, int maxLabels) {}

  /** Whole decoded plan. */
  public record PlanData(
      int planSchema,
      Worker worker,
      MethodBind method,
      String sourceSha256,
      String docSha256,
      String profile,
      String descriptor,
      List<ReservedSlot> reserved,
      List<SlotRange> slots,
      List<Op> code,
      Admission admission,
      Limits limits) {
    /** Compact constructor canonicalizing null rejection and copies. */
    public PlanData {
      Objects.requireNonNull(worker, "worker");
      Objects.requireNonNull(method, "method");
      Objects.requireNonNull(sourceSha256, "source_sha256");
      Objects.requireNonNull(docSha256, "doc_sha256");
      Objects.requireNonNull(profile, "profile");
      Objects.requireNonNull(descriptor, "descriptor");
      Objects.requireNonNull(admission, "admission");
      Objects.requireNonNull(limits, "limits");
      reserved = List.copyOf(reserved);
      slots = List.copyOf(slots);
      code = List.copyOf(code);
    }
  }

  /** One physical JVM op; the closed v1 grammar. */
  public sealed interface Op
      permits LoadOp, StoreOp, LdcLongOp, LdcIntOp, GetFieldOp, SimpleOp,
          BranchOp, LabelOp, IreturnOp, GetOwnInfoOp, PutNextOp {}

  /** {@code aload}/{@code lload}/{@code iload} with a slot operand. */
  public record LoadOp(String op, int slot) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public LoadOp {
      Objects.requireNonNull(op, "load.op");
    }
  }

  /** {@code lstore}/{@code istore} with a slot operand. */
  public record StoreOp(String op, int slot) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public StoreOp {
      Objects.requireNonNull(op, "store.op");
    }
  }

  /** {@code ldc_long} with a canonical-int64 decimal string value. */
  public record LdcLongOp(long value) implements Op {}

  /** {@code ldc_int} with an in-range int value. */
  public record LdcIntOp(int value) implements Op {}

  /** {@code getfield} with owner/name/descriptor strings. */
  public record GetFieldOp(String owner, String name, String descriptor)
      implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public GetFieldOp {
      Objects.requireNonNull(owner, "getfield.owner");
      Objects.requireNonNull(name, "getfield.name");
      Objects.requireNonNull(descriptor, "getfield.descriptor");
    }
  }

  /** Operand-free ALU/stack op: {@code laload}/{@code lastore}/
   * {@code ladd}/{@code lsub}/{@code lmul}/{@code lcmp}, plus the v1.1
   * {@code land}/{@code lor}/{@code lxor} (admitted only under
   * {@link Plan#GATE_V11} or {@link Plan#GATE_V12}), the v1.2
   * {@code lshl}/{@code lshr}/{@code lushr} (admitted only under
   * {@link Plan#GATE_V12}, each with a preceding {@code ldc_int}
   * 0..63 count), and the v1.4 {@code fadd}/{@code dadd},
   * {@code int_bits_to_float}/{@code float_to_raw_int_bits},
   * {@code long_bits_to_double}/{@code double_to_raw_long_bits} and
   * {@code i2l} (admitted only under {@link Plan#GATE_V14}, each
   * inside its closed template). */
  public record SimpleOp(String op) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public SimpleOp {
      Objects.requireNonNull(op, "simple.op");
    }
  }

  /** {@code ifeq}/{@code iflt}/{@code goto} with a label target. */
  public record BranchOp(String op, String target) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public BranchOp {
      Objects.requireNonNull(op, "branch.op");
      Objects.requireNonNull(target, "branch.target");
    }
  }

  /** Symbolic label with its declared definite-init merge state. */
  public record LabelOp(String name, List<Integer> initialized) implements Op {
    /** Compact constructor canonicalizing null rejection and copies. */
    public LabelOp {
      Objects.requireNonNull(name, "label.name");
      initialized = List.copyOf(initialized);
    }
  }

  /** Terminal {@code ireturn}: exactly one, last. */
  public record IreturnOp() implements Op {}

  /**
   * Resolved tail-call target identity {@code {entity, unit, module,
   * name, ns}} with optional bounded {@code ord}. The parent key is
   * absent by construction: this record cannot represent a parented
   * identity, so a parented wire identity refuses at decode instead
   * of laundering through here.
   */
  public record TargetIdent(
      String entity, String unit, String module, String name, String ns, Integer ord) {
    /** Compact constructor canonicalizing null rejection. */
    public TargetIdent {
      Objects.requireNonNull(entity, "target.identity.entity");
      Objects.requireNonNull(unit, "target.identity.unit");
      Objects.requireNonNull(module, "target.identity.module");
      Objects.requireNonNull(name, "target.identity.name");
      Objects.requireNonNull(ns, "target.identity.ns");
    }
  }

  /**
   * Resolved tail-call target {@code {identity, method: {owner, name},
   * class_entry}}: exact full identity plus the bound method and class
   * rows from the same verified record. Owner equality, {@code
   * owner.class} shape, and non-self rules are enforced by validation,
   * not by this carrier.
   */
  public record TailTarget(TargetIdent identity, MethodBind method, String classEntry) {
    /** Compact constructor canonicalizing null rejection. */
    public TailTarget {
      Objects.requireNonNull(identity, "target.identity");
      Objects.requireNonNull(method, "target.method");
      Objects.requireNonNull(classEntry, "target.class_entry");
    }
  }

  /** {@code get_own_info} with its exact resolved target operand. */
  public record GetOwnInfoOp(TailTarget target) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public GetOwnInfoOp {
      Objects.requireNonNull(target, "get_own_info.target");
    }
  }

  /** {@code put_next} with no operands. */
  public record PutNextOp() implements Op {}

  /**
   * Codegen-resolved tail-call context: the plan-hashed target, the
   * actual emitted owner binary name, and the {@code int} info label
   * built only after the final Codegen block/entry-map checks.
   * Replay verifies the context matches the plan target exactly;
   * legacy replay without a context refuses v1.5 plans.
   */
  public record ResolvedTarget(TailTarget target, String actualOwner, int infoLabel) {
    /** Compact constructor canonicalizing null rejection. */
    public ResolvedTarget {
      Objects.requireNonNull(target, "resolved.target");
      Objects.requireNonNull(actualOwner, "resolved.actualOwner");
    }
  }
}
