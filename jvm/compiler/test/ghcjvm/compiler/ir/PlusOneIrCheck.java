// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import java.util.ArrayList;
import java.util.List;

/**
 * Checks for {@link IrV0}: builder refusals, the canonical raw-
 * {@code Int#} worker construction, and the worker shape gate.
 *
 * <p>Shape gate: the captured JSTG must confirm the worker
 * {@code [#+-1]} (one {@code +#} with literal {@code 1#} over the raw
 * input). Anything else refuses rather than widening v0:
 * refuse-not-widen. Unboxing/forcing live caller-side, outside v0.
 *
 * <p>Run: {@code javac --release 25 -d <classes> IrV0.java
 * PlusOneIrCheck.java && java -cp <classes>
 * ghcjvm.compiler.ir.PlusOneIrCheck}.
 */
public final class PlusOneIrCheck {
  private PlusOneIrCheck() {}
  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static void expectRefused(String name, Runnable body) {
    boolean refused = false;
    try {
      body.run();
    } catch (IrV0.Refused expected) {
      refused = true;
    }
    check(name, refused);
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.err.println("usage: PlusOneIrCheck");
      System.exit(2);
    }
    refusals();
    plusOneShape();
    shapeGate();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("PlusOneIrCheck: " + checks + " checks passed");
  }

  private static void refusals() {
    expectRefused("R3 node cap", () -> {
      IrV0.Builder b = new IrV0.Builder();
      b.param(0);
      for (int i = 0; i < 64; i++) {
        b.constI64(i);
      }
    });
    expectRefused("R5 operand out of range", () -> new IrV0.Builder().primAddInt(0, 0));
    expectRefused("R5 forward reference", () -> {
      IrV0.Builder b = new IrV0.Builder();
      int p = b.param(0);
      b.primAddInt(p, p + 7);
    });
    boolean legalOk = false;
    try {
      IrV0.Builder b = new IrV0.Builder();
      int p = b.param(0);
      int c = b.constI64(1L);
      int r = b.primAddInt(p, c);
      IrV0.IrFunc f = b.finish("ok", r);
      legalOk = f.root() == r && f.nodes().size() == 3;
    } catch (IrV0.Refused e) {
      legalOk = false;
    }
    check("I64 params add legally", legalOk);
    expectRefused("R7 duplicate param", () -> {
      IrV0.Builder b = new IrV0.Builder();
      b.param(0);
      b.param(0);
    });
    expectRefused("R7 param gap", () -> {
      IrV0.Builder b = new IrV0.Builder();
      b.param(0);
      b.param(2);
    });
    expectRefused("R8 empty finish", () -> new IrV0.Builder().finish("e", 0));
    expectRefused("R8 empty finish", () -> new IrV0.Builder().finish("e", 0));
    expectRefused("R11 use after finish", () -> {
      IrV0.Builder b = new IrV0.Builder();
      int p = b.param(0);
      int c = b.constI64(1L);
      b.finish("e", b.primAddInt(p, c));
      b.constI64(2L);
    });
    expectRefused("R11 double finish", () -> {
      IrV0.Builder b = new IrV0.Builder();
      int p = b.param(0);
      int c = b.constI64(1L);
      int r = b.primAddInt(p, c);
      b.finish("e", r);
      b.finish("e", r);
    });
    expectRefused("R13 blank name", () -> {
      IrV0.Builder b = new IrV0.Builder();
      int p = b.param(0);
      int c = b.constI64(1L);
      b.finish(" ", b.primAddInt(p, c));
    });
  }

  private static void plusOneShape() {
    IrV0.IrFunc f = IrV0.plusOne();
    check("name", "plusOne".equals(f.name()));
    check("3 nodes", f.nodes().size() == 3);
    check("root 2", f.root() == 2);
    List<IrV0.Node> ns = f.nodes();
    check("n0 Param I64", ns.get(0).opcode() == IrV0.OP_PARAM
        && ns.get(0).ty() == IrV0.Ty.I64);
    check("n1 ConstI64 1", ns.get(1).opcode() == IrV0.OP_CONST_I64
        && ns.get(1).ty() == IrV0.Ty.I64 && ns.get(1).imm() == 1L);
    check("n2 PrimAddInt", ns.get(2).opcode() == IrV0.OP_PRIM_ADD_INT
        && ns.get(2).ty() == IrV0.Ty.I64
        && java.util.Arrays.equals(ns.get(2).operands(), new int[] {0, 1}));
    check("kinds", IrV0.nodeKinds().equals(
        List.of("Param", "ConstI64", "PrimAddInt")));
    check("cap 64", IrV0.MAX_NODES == 64);
  }

  /**
   * The worker shape gate. The captured JSTG must confirm the worker
   * {@code [+-1]}: one {@code +#} with literal {@code 1#} over the raw
   * input. Unboxing/forcing live caller-side, outside v0, so the gate
   * takes no position on them. Every other sequence refuses instead of
   * widening v0.
   */
  static void requirePlusOneWorkerShape(List<String> steps) {
    List<String> want = List.of("+#-1");
    if (steps == null || !steps.equals(want)) {
      throw new IrV0.Refused("shape gate: captured JSTG worker is not exactly "
          + "+#-1 over the raw input; got " + steps);
    }
  }

  private static void shapeGate() {
    boolean exactOk = false;
    try {
      requirePlusOneWorkerShape(List.of("+#-1"));
      exactOk = true;
    } catch (IrV0.Refused e) {
      exactOk = false;
    }
    check("exact worker shape passes", exactOk);
    List<List<String>> nearMiss = new ArrayList<>();
    nearMiss.add(List.of());
    nearMiss.add(List.of("+#"));
    nearMiss.add(List.of("+#-2"));
    nearMiss.add(List.of("unbox", "+#-1"));
    nearMiss.add(List.of("+#-1", "rebox"));
    nearMiss.add(null);
    int refused = 0;
    for (List<String> shape : nearMiss) {
      try {
        requirePlusOneWorkerShape(shape);
      } catch (IrV0.Refused expected) {
        refused++;
      }
    }
    check("6 near-miss shapes refused", refused == nearMiss.size());
  }
}
