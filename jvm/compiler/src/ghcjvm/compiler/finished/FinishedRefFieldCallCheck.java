// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.List;

/**
 * Case-unpack static-call admission: {@code HeapClosureOps.refField} and
 * {@code HeapClosureOps.wordField} verify with their exact descriptors while
 * unlisted statics and wrong descriptors still refuse fail-closed.
 *
 * <p>See Note [Heap closure field unpacking] in {@link FinishedModuleReplay}.
 * No compiler or JVM program execution happens here; every leg builds a
 * synthetic entry-style finished method and runs the production
 * {@link FinishedModuleReplay#verify} gate.
 */
public final class FinishedRefFieldCallCheck {
  private FinishedRefFieldCallCheck() {}

  private static int checks;
  private static int failures;

  /** Counts one named check, echoing the plan check idiom. */
  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
    }
    System.out.println((ok ? "PASS " : "FAIL ") + name);
  }

  /** The exact field-reader triple the case lowering emits for REFs. */
  private static FinishedModuleReplay.InvokeOp refFieldCall() {
    return new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.HeapClosureOps", "refField",
        "(Ljava/lang/Object;I)Ljava/lang/Object;");
  }

  /** The exact field-reader triple the case lowering emits for words. */
  private static FinishedModuleReplay.InvokeOp wordFieldCall() {
    return new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.HeapClosureOps", "wordField",
        "(Ljava/lang/Object;I)J");
  }

  /**
   * One entry-style method whose tail stages a closure local through the
   * given unpack call: reserve prefix, then {@code aload closure, ldc
   * index, unpack, discard}, then the zero status. Carries no Fiber
   * pushes, pops, allocations, or casts, so every window outside the
   * static-call gate stays vacuous.
   */
  private static FinishedModuleReplay.FinishedMethod unpackMethod(
      String label, FinishedModuleReplay.InvokeOp unpack, boolean word) {
    String ready = label + "ready";
    List<FinishedModuleReplay.Op> code = new ArrayList<>(List.of(
        new FinishedModuleReplay.LabelOp(label),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserve", "(II)Z"),
        new FinishedModuleReplay.IfNeOp(ready),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserveFailed", "()I"),
        new FinishedModuleReplay.IReturnOp(),
        new FinishedModuleReplay.LabelOp(ready),
        new FinishedModuleReplay.LoadOp("aload", 2),
        new FinishedModuleReplay.LdcIntOp(0),
        unpack,
        word ? new FinishedModuleReplay.Pop2Op() : new FinishedModuleReplay.PopOp(),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.IReturnOp()));
    FinishedModuleReplay.Binding binding = new FinishedModuleReplay.Binding(
        "binding", "main", "Main", label, "v", null, null);
    FinishedModuleReplay.MethodInfo info = new FinishedModuleReplay.MethodInfo(
        7, FinishedModuleReplay.InfoKind.FUNCTION, label, 0, 0, 0, 0, 0, false);
    return new FinishedModuleReplay.FinishedMethod(binding, "hs/main/Main", label,
        "(Lghcjvm/rts/Fiber;)I", "0".repeat(64), "1".repeat(64), 4, List.of(info), code);
  }

  /** Verifies one synthetic method against itself as the module context. */
  private static void verifySelf(FinishedModuleReplay.FinishedMethod method) {
    FinishedModuleReplay.verify(method, List.of(method));
  }

  /** True when verification refuses with a message containing the marker. */
  private static boolean refusesWith(
      FinishedModuleReplay.FinishedMethod method, String marker) {
    try {
      verifySelf(method);
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      return refused.getMessage() != null && refused.getMessage().contains(marker);
    }
    return false;
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException(
          "usage: FinishedRefFieldCallCheck (no arguments)");
    }
    // Regression (cgrun027/job-1127): the exact previously-refused
    // refField triple now verifies.
    boolean refOk;
    try {
      verifySelf(unpackMethod("b7", refFieldCall(), false));
      refOk = true;
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      System.out.println("refField refused: " + refused.getMessage());
      refOk = false;
    }
    check("refField exact triple verifies", refOk);
    // Positive: the sibling word reader verifies with its exact descriptor.
    boolean wordOk;
    try {
      verifySelf(unpackMethod("b7", wordFieldCall(), true));
      wordOk = true;
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      System.out.println("wordField refused: " + refused.getMessage());
      wordOk = false;
    }
    check("wordField exact triple verifies", wordOk);
    // Positive: one method staging both unpack shapes verifies.
    boolean bothOk;
    try {
      List<FinishedModuleReplay.Op> code =
          new ArrayList<>(unpackMethod("b7", refFieldCall(), false).code());
      code.add(code.size() - 2, new FinishedModuleReplay.LoadOp("aload", 2));
      code.add(code.size() - 2, new FinishedModuleReplay.LdcIntOp(1));
      code.add(code.size() - 2, wordFieldCall());
      code.add(code.size() - 2, new FinishedModuleReplay.Pop2Op());
      FinishedModuleReplay.FinishedMethod base =
          unpackMethod("b7", refFieldCall(), false);
      FinishedModuleReplay.FinishedMethod both = new FinishedModuleReplay.FinishedMethod(
          base.binding(), base.owner(), base.name(), base.descriptor(),
          base.docHash(), base.srcHash(), base.maxLocals(), base.infos(), code);
      verifySelf(both);
      bothOk = true;
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      System.out.println("combined unpack refused: " + refused.getMessage());
      bothOk = false;
    }
    check("combined refField plus wordField verifies", bothOk);
    // Negative: a real but unlisted RTS entry still refuses fail-closed.
    check("unlisted HeapClosureOps.closureSize refuses",
        refusesWith(unpackMethod("b7", new FinishedModuleReplay.InvokeOp("invokestatic",
            "ghcjvm.rts.HeapClosureOps", "closureSize",
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"), false),
            "unlisted static call"));
    // Negative: a listed name with the wrong descriptor still refuses.
    check("refField with wordField descriptor refuses",
        refusesWith(unpackMethod("b7", new FinishedModuleReplay.InvokeOp("invokestatic",
            "ghcjvm.rts.HeapClosureOps", "refField",
            "(Ljava/lang/Object;I)J"), false),
            "unlisted static call"));
    // Negative: an arbitrary JDK static still refuses fail-closed.
    check("arbitrary System.exit refuses",
        refusesWith(unpackMethod("b7", new FinishedModuleReplay.InvokeOp("invokestatic",
            "java.lang.System", "exit", "(I)V"), false),
            "unlisted static call"));
    if (failures != 0) {
      throw new AssertionError(
          failures + " of " + checks + " refField checks failed");
    }
    System.out.println("FinishedRefFieldCallCheck: " + checks + " checks passed");
  }
}
