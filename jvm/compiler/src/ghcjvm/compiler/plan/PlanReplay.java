// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.util.HashMap;
import java.util.Map;

/**
 * Replays a checked whole-method plan v1 or v1.1 to Class-File API calls.
 *
 * <p>Mechanical replay only: labels, scopes, hierarchy, and bytes are
 * the adapter's job, while slots, opcodes, immediates, and order are
 * Haskell's. Every op maps to exactly one {@link CodeBuilder} call in
 * array order; branch targets resolve to builder labels. This class
 * never interprets JSTG, chooses opcodes, allocates slots, or invents
 * lowering: it re-verifies the plan first and refuses unverified
 * input the same way.
 */
public final class PlanReplay {
  private PlanReplay() {}

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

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

  private static void replayChecked(CodeBuilder cb, Plan.PlanData plan) {
    Map<String, java.lang.classfile.Label> labels = new HashMap<>();
    for (Plan.Op op : plan.code()) {
      if (op instanceof Plan.LabelOp label) {
        labels.computeIfAbsent(label.name(), name -> cb.newLabel());
      }
    }
    for (Plan.Op op : plan.code()) {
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
