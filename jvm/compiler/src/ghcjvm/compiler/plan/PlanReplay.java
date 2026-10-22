// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_Float;
import static java.lang.constant.ConstantDescs.CD_double;
import static java.lang.constant.ConstantDescs.CD_float;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.HashMap;
import java.util.Map;

/**
 * Replays a checked whole-method plan v1 through v1.4 to Class-File
 * API calls.
 *
 * <p>Mechanical replay only: labels, scopes, hierarchy, and bytes are
 * the adapter's job, while slots, opcodes, immediates, and order are
 * Haskell's. Every op maps to exactly one {@link CodeBuilder} call in
 * array order; branch targets resolve to builder labels. This class
 * never interprets JSTG, chooses opcodes, allocates slots, or invents
 * lowering: it re-verifies the plan first and refuses unverified
 * input the same way.
 *
 * <p>The v1.4 FP ops replay as one fixed call each (ADR 0028): the
 * four raw-bit conversions name only their frozen {@code java.lang}
 * owner/name/descriptor, {@code fadd}/{@code dadd}/{@code i2l} map to
 * the matching builder call. No generic invocation exists.
 */
public final class PlanReplay {
  private PlanReplay() {}

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  /** Fixed ADR 0028 descriptor for {@code Float.intBitsToFloat(I)F}. */
  private static final MethodTypeDesc I_F =
      MethodTypeDesc.of(CD_float, CD_int);
  /** Fixed ADR 0028 descriptor for {@code Float.floatToRawIntBits(F)I}. */
  private static final MethodTypeDesc F_I =
      MethodTypeDesc.of(CD_int, CD_float);
  /** Fixed ADR 0028 descriptor for {@code Double.longBitsToDouble(J)D}. */
  private static final MethodTypeDesc J_D =
      MethodTypeDesc.of(CD_double, CD_long);
  /** Fixed ADR 0028 descriptor for {@code Double.doubleToRawLongBits(D)J}. */
  private static final MethodTypeDesc D_J =
      MethodTypeDesc.of(CD_long, CD_double);
  /** Fixed Goal29 owner for {@code Math.sqrt(D)D}. */
  private static final ClassDesc CD_MATH = ClassDesc.of("java.lang.Math");
  /** Fixed Goal29 descriptor for {@code Math.sqrt(D)D}. */
  private static final MethodTypeDesc D_D =
      MethodTypeDesc.of(CD_double, CD_double);
  /** Fixed Goal29 owner for {@code Long.reverse(J)J}. */
  private static final ClassDesc CD_LONG = ClassDesc.of("java.lang.Long");
  /** Fixed Goal29 descriptor for {@code Long.reverse(J)J}. */
  private static final MethodTypeDesc J_J =
      MethodTypeDesc.of(CD_long, CD_long);
  /** Fixed Goal29 descriptor for {@code Long.divideUnsigned(JJ)J} and {@code Long.remainderUnsigned(JJ)J}. */
  private static final MethodTypeDesc JJ_J =
      MethodTypeDesc.of(CD_long, CD_long, CD_long);

  /**
   * Verifies {@code plan} and replays it into {@code cb} in array order.
   *
   * @param cb the method body builder owned by the caller (parent-owned
   *     Codegen/method glue selects the method, not this class)
   * @param plan the decoded plan to replay
   */
  public static void replay(CodeBuilder cb, Plan.PlanData plan) {
    if (cb == null || plan == null) {
      throw new PlanRefused("replay needs a builder and a plan");
    }
    PlanVerify.verify(plan);
    try {
      replayChecked(cb, plan);
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("replay internal refusal: " + e);
    }
  }

  /**
   * Resolved v1.5 replay (accepted ADR 0029 amendment): replays a
   * tail-call plan with the concrete Codegen-resolved target context.
   * The context must match the plan-hashed target exactly (identity,
   * method, class entry) and name the plan's own method owner;
   * {@code infoLabel} arrives built from the final Codegen
   * block/entry-map checks. Legacy {@link #replay} without a context
   * refuses v1.5 plans; there is no fallback.
   *
   * @param cb the method body builder owned by the caller
   * @param plan the decoded v1.5 plan to replay
   * @param resolved the Codegen-resolved target context
   */
  public static void replayResolved(
      CodeBuilder cb, Plan.PlanData plan, Plan.ResolvedTarget resolved) {
    if (cb == null || plan == null || resolved == null) {
      throw new PlanRefused("resolved replay needs a builder, a plan, and a target");
    }
    if (!Plan.GATE_V15.equals(plan.admission().gate())) {
      throw new PlanRefused("resolved replay needs the v1.5 gate");
    }
    PlanVerify.verify(plan);
    Plan.TailTarget hashed = null;
    int infos = 0;
    int puts = 0;
    for (Plan.Op op : plan.code()) {
      if (op instanceof Plan.GetOwnInfoOp get) {
        hashed = get.target();
        infos++;
      } else if (op instanceof Plan.PutNextOp) {
        puts++;
      }
    }
    if (hashed == null || infos != 1 || puts != 1) {
      throw new PlanRefused("resolved replay needs one get_own_info and one put_next");
    }
    if (!resolved.target().equals(hashed)) {
      throw new PlanRefused("resolved target differs from the plan-hashed target");
    }
    if (!resolved.actualOwner().equals(plan.method().owner())) {
      throw new PlanRefused("resolved owner differs from the plan method owner");
    }
    if (resolved.infoLabel() < 0
        || !("b" + resolved.infoLabel()).equals(hashed.method().name())) {
      throw new PlanRefused("resolved info label disagrees with the hashed method name");
    }
    try {
      replayResolvedChecked(cb, plan, resolved);
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("resolved replay internal refusal: " + e);
    }
  }

  private static void replayResolvedChecked(
      CodeBuilder cb, Plan.PlanData plan, Plan.ResolvedTarget resolved) {
    Map<String, java.lang.classfile.Label> labels = new HashMap<>();
    for (Plan.Op op : plan.code()) {
      if (op instanceof Plan.LabelOp label) {
        labels.computeIfAbsent(label.name(), name -> cb.newLabel());
      }
    }
    ClassDesc infoArray = ClassDesc.of("ghcjvm.rts.Info").arrayType();
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    for (Plan.Op op : plan.code()) {
      if (op instanceof Plan.GetOwnInfoOp get) {
        if (!get.target().equals(resolved.target())) {
          throw new PlanRefused("resolved replay target mismatch at get_own_info");
        }
        cb.getfield(
            ClassDesc.of(resolved.actualOwner().replace('/', '.')),
            "infos",
            infoArray);
        cb.ldc(resolved.infoLabel());
        cb.aaload();
      } else if (op instanceof Plan.PutNextOp) {
        cb.putfield(fiber, "next", info);
      } else {
        replayOne(cb, labels, op);
      }
    }
  }

  private static void replayChecked(CodeBuilder cb, Plan.PlanData plan) {
    for (Plan.Op op : plan.code()) {
      if (op instanceof Plan.GetOwnInfoOp) {
        throw new PlanRefused(
            "get_own_info needs resolved replay with a Codegen target");
      }
      if (op instanceof Plan.PutNextOp) {
        throw new PlanRefused(
            "put_next needs resolved replay with a Codegen target");
      }
    }
    Map<String, java.lang.classfile.Label> labels = new HashMap<>();
    for (Plan.Op op : plan.code()) {
      if (op instanceof Plan.LabelOp label) {
        labels.computeIfAbsent(label.name(), name -> cb.newLabel());
      }
    }
    for (Plan.Op op : plan.code()) {
      replayOne(cb, labels, op);
    }
  }

  private static void replayOne(
      CodeBuilder cb, Map<String, java.lang.classfile.Label> labels, Plan.Op op) {
    {
      if (op instanceof Plan.LoadOp load) {
        switch (load.op()) {
          case "aload" -> cb.aload(load.slot());
          case "lload" -> cb.lload(load.slot());
          case "iload" -> cb.iload(load.slot());
          default -> throw new PlanRefused("replay unknown load " + load.op());
        }
      } else if (op instanceof Plan.StoreOp store) {
        switch (store.op()) {
          case "lstore" -> cb.lstore(store.slot());
          case "istore" -> cb.istore(store.slot());
          default -> throw new PlanRefused("replay unknown store " + store.op());
        }
      } else if (op instanceof Plan.LdcLongOp c) {
        cb.ldc(Long.valueOf(c.value()));
      } else if (op instanceof Plan.LdcIntOp c) {
        cb.ldc(Integer.valueOf(c.value()));
      } else if (op instanceof Plan.GetFieldOp f) {
        // The plan names the owner in internal slash form
        // (ghcjvm/rts/Fiber); ClassDesc.of takes the binary name.
        cb.getfield(ClassDesc.of(f.owner().replace('/', '.')), f.name(),
            arrayOrClass(f.descriptor()));
      } else if (op instanceof Plan.SimpleOp simple) {
        switch (simple.op()) {
          case "laload" -> cb.laload();
          case "lastore" -> cb.lastore();
          case "ladd" -> cb.ladd();
          case "lsub" -> cb.lsub();
          case "lmul" -> cb.lmul();
          case "lcmp" -> cb.lcmp();
          case "land" -> cb.land();
          case "lor" -> cb.lor();
          case "lxor" -> cb.lxor();
          case "lshl" -> cb.lshl();
          case "lshr" -> cb.lshr();
          case "lushr" -> cb.lushr();
          case "l2i" -> cb.l2i();
          case "int_bits_to_float" ->
              cb.invokestatic(CD_Float, "intBitsToFloat", I_F);
          case "float_to_raw_int_bits" ->
              cb.invokestatic(CD_Float, "floatToRawIntBits", F_I);
          case "long_bits_to_double" ->
              cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
          case "double_to_raw_long_bits" ->
              cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
          case "fadd" -> cb.fadd();
          case "dadd" -> cb.dadd();
          case "fmul" -> cb.fmul();
          case "dmul" -> cb.dmul();
          case "fdiv" -> cb.fdiv();
          case "ddiv" -> cb.ddiv();
          case "f2d" -> cb.f2d();
          case "d2f" -> cb.d2f();
          case "dsqrt" -> cb.invokestatic(CD_MATH, "sqrt", D_D);
          case "lreverse" -> cb.invokestatic(CD_LONG, "reverse", J_J);
          case "ludiv" -> cb.invokestatic(CD_LONG, "divideUnsigned", JJ_J);
          case "lurem" -> cb.invokestatic(CD_LONG, "remainderUnsigned", JJ_J);
          case "i2l" -> cb.i2l();
          case "fcmpg" -> cb.fcmpg();
          case "fcmpl" -> cb.fcmpl();
          case "dcmpg" -> cb.dcmpg();
          case "dcmpl" -> cb.dcmpl();
          default -> throw new PlanRefused("replay unknown op " + simple.op());
        }
      } else if (op instanceof Plan.BranchOp branch) {
        java.lang.classfile.Label target = labels.get(branch.target());
        if (target == null) {
          throw new PlanRefused(
              "replay missing label `" + branch.target() + "`");
        }
        switch (branch.op()) {
          case "ifeq" -> cb.ifeq(target);
          case "iflt" -> cb.iflt(target);
          case "goto" -> cb.goto_(target);
          default -> throw new PlanRefused("replay unknown branch " + branch.op());
        }
      } else if (op instanceof Plan.LabelOp label) {
        java.lang.classfile.Label target = labels.get(label.name());
        if (target == null) {
          throw new PlanRefused("replay missing label `" + label.name() + "`");
        }
        cb.labelBinding(target);
      } else if (op instanceof Plan.IreturnOp) {
        cb.ireturn();
      } else if (op instanceof Plan.GetOwnInfoOp) {
        throw new PlanRefused(
            "get_own_info needs resolved replay with a Codegen target");
      } else if (op instanceof Plan.PutNextOp) {
        throw new PlanRefused(
            "put_next needs resolved replay with a Codegen target");
      } else {
        throw new PlanRefused("replay unknown op shape");
      }
    }
  }

  private static ClassDesc arrayOrClass(String descriptor) {
    if ("[J".equals(descriptor)) {
      return ConstantDescs.CD_long.arrayType();
    }
    throw new PlanRefused("replay unexpected descriptor `" + descriptor + "`");
  }
}
