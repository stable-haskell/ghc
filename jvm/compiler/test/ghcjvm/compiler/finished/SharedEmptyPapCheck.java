// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.List;

/**
 * Shared-empty {@code Pap.ofFunction} replay checks: the 6-op staged-action
 * window the empty-sat lowering emits for fully-empty sats. Covers the
 * staged-Apply status gate (worker formal 2 and 3, identical contiguous
 * Apply tail, zero cloning constructions) and the saved-ref force
 * TVar-carry tail/pins variant (tv-disjoint action slot, no scratch slots).
 * Each refusal flips exactly one shared-empty rule. The positive shapes
 * mirror the bound-corpus catch-stm envelope's empty-SAT
 * {@code Pap.ofFunction} staging, proving it replays cleanly through
 * {@code FinishedModuleReplay}.
 */
public final class SharedEmptyPapCheck {
  private SharedEmptyPapCheck() {}

  private static final String OWNER = "hs/u/M";
  private static final FinishedModuleReplay.Binding BINDING =
      new FinishedModuleReplay.Binding("binding", "u", "M", "v", "v", null, null);

  public static void main(String[] args) {
    checkWordChainPositive();
    checkWordChainRefusals();
    checkRefWordChainPositive();
    checkRefWordChainRefusals();
    checkForceCarryPositive();
    checkForceCarryRefusals();
    System.out.println("PASS shared-empty Pap.ofFunction (Apply-status plus force-carry)");
  }

  // ---------------------------------------------------------- Apply-status

  private static void checkWordChainPositive() {
    FinishedModuleReplay.MethodInfo worker =
        info(7, FinishedModuleReplay.InfoKind.FUNCTION, "w", 2);
    FinishedModuleReplay.FinishedMethod method = entryWordChain(worker);
    FinishedModuleReplay.FinishedMethod workerMethod = workerMethod(worker);
    FinishedModuleReplay.verify(method, List.of(workerMethod, method));
  }

  private static void checkWordChainRefusals() {
    FinishedModuleReplay.MethodInfo worker =
        info(7, FinishedModuleReplay.InfoKind.FUNCTION, "w", 2);
    FinishedModuleReplay.FinishedMethod good = entryWordChain(worker);
    FinishedModuleReplay.FinishedMethod workerMethod = workerMethod(worker);
    List<FinishedModuleReplay.FinishedMethod> module =
        List.of(workerMethod, good);
    expectRefused("altered first-apply target refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 14,
            new FinishedModuleReplay.LoadOp("aload", 5)), module));
    expectRefused("altered word operand refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 15,
            new FinishedModuleReplay.LoadOp("aload", 2)), module));
    expectRefused("altered first-apply fiber feed refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 13,
            new FinishedModuleReplay.LoadOp("aload", 0)), module));
    expectRefused("altered pushInfo fiber feed refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 7,
            new FinishedModuleReplay.LoadOp("aload", 0)), module));
    expectRefused("non-immediate final void refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 30,
            new FinishedModuleReplay.PopOp()), module));
    expectRefused("action slot overwritten before the stage refuses",
        () -> FinishedModuleReplay.verify(insertAt(good, 10,
            new FinishedModuleReplay.StoreOp("astore", 7)), module));
    expectRefused("non-r0 subsequent target refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 27,
            new FinishedModuleReplay.LdcIntOp(1)), module));
    expectRefused("non-FUNCTION worker refuses",
        () -> FinishedModuleReplay.verify(good,
            List.of(workerMethod(returnPoint(7)), good)));
    expectRefused("mismatched worker formal refuses",
        () -> FinishedModuleReplay.verify(good,
            List.of(workerMethod(info(7,
                FinishedModuleReplay.InfoKind.FUNCTION, "w", 3)), good)));
    expectRefused("undeclared worker row refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 3,
            new FinishedModuleReplay.LdcIntOp(9)), module));
    expectRefused("swapped construction triple refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 5,
            new FinishedModuleReplay.InvokeOp("invokestatic",
                "ghcjvm.rts.Pap", "descriptor",
                "(Ljava/lang/String;)Lghcjvm/rts/Info;")), module));
    expectRefused("receiver action slot refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 6,
            new FinishedModuleReplay.StoreOp("astore", 1)), module));
    expectRefused("cloning intrusion refuses",
        () -> FinishedModuleReplay.verify(insertAt(good, 4,
            new FinishedModuleReplay.NewOp("ghcjvm.rts.Pap")), module));
    // Note [Pap.ofN for sat capture]: a cloning ofN capture inside a
    // shared-empty chain breaks its whole-method absence guard.
    expectRefused("ofN cloning intrusion refuses",
        () -> FinishedModuleReplay.verify(insertAt(good, 4,
            new FinishedModuleReplay.InvokeOp("invokestatic", "ghcjvm.rts.Pap", "ofN",
                "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)"
                    + "Lghcjvm/rts/Pap;")), module));
  }

  private static void checkRefWordChainPositive() {
    FinishedModuleReplay.MethodInfo worker =
        info(7, FinishedModuleReplay.InfoKind.FUNCTION, "w", 3);
    FinishedModuleReplay.FinishedMethod method = entryRefWordChain(worker);
    FinishedModuleReplay.FinishedMethod workerMethod = workerMethod(worker);
    FinishedModuleReplay.verify(method, List.of(workerMethod, method));
  }

  private static void checkRefWordChainRefusals() {
    FinishedModuleReplay.MethodInfo worker =
        info(7, FinishedModuleReplay.InfoKind.FUNCTION, "w", 3);
    FinishedModuleReplay.FinishedMethod good = entryRefWordChain(worker);
    FinishedModuleReplay.FinishedMethod workerMethod = workerMethod(worker);
    List<FinishedModuleReplay.FinishedMethod> module =
        List.of(workerMethod, good);
    expectRefused("altered second-stage feed refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 25,
            new FinishedModuleReplay.LoadOp("aload", 2)), module));
    expectRefused("gap between stages refuses",
        () -> FinishedModuleReplay.verify(insertAt(good, 24,
            new FinishedModuleReplay.LoadOp("aload", 2)), module));
  }

  // ---------------------------------------------------------- force-carry

  private static void checkForceCarryPositive() {
    FinishedModuleReplay.MethodInfo worker =
        info(7, FinishedModuleReplay.InfoKind.FUNCTION, "w", 3);
    FinishedModuleReplay.FinishedMethod workerMethod = workerMethod(worker);
    FinishedModuleReplay.FinishedMethod force = forceShared(worker);
    FinishedModuleReplay.verify(force, List.of(workerMethod, force));
    // Straight-line variant without the stable reserve also admits.
    FinishedModuleReplay.FinishedMethod straight = straightShared(worker, force);
    FinishedModuleReplay.verify(straight, List.of(workerMethod, straight));
  }

  private static void checkForceCarryRefusals() {
    FinishedModuleReplay.MethodInfo worker =
        info(7, FinishedModuleReplay.InfoKind.FUNCTION, "w", 3);
    FinishedModuleReplay.FinishedMethod workerMethod = workerMethod(worker);
    FinishedModuleReplay.FinishedMethod good = forceShared(worker);
    List<FinishedModuleReplay.FinishedMethod> module =
        List.of(workerMethod, good);
    expectRefused("reloaded from another local refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 37,
            new FinishedModuleReplay.LoadOp("aload", 6)), module));
    expectRefused("forged intervening call refuses",
        () -> FinishedModuleReplay.verify(insertAt(good, 27,
            new FinishedModuleReplay.InvokeOp("invokestatic",
                "ghcjvm.rts.Pap", "descriptor",
                "(Ljava/lang/String;)Lghcjvm/rts/Info;")), module));
    expectRefused("without the atom unbox refuses",
        () -> FinishedModuleReplay.verify(removeAt(removeAt(good, 20), 20), module));
    expectRefused("feeding a different action refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 36,
            new FinishedModuleReplay.LoadOp("aload", 4)), module));
    expectRefused("non-tv ref operand refuses",
        () -> FinishedModuleReplay.verify(mutate(good, 37,
            new FinishedModuleReplay.LoadOp("lload", 2)), module));
    expectRefused("tv aliased onto the word second half refuses",
        () -> FinishedModuleReplay.verify(
            replaceSlot(good, 8, 3, false), module));
    expectRefused("tv aliased onto the action slot refuses",
        () -> FinishedModuleReplay.verify(
            replaceSlot(good, 8, 7, false), module));
    expectRefused("applyWord loading a different word local refuses",
        () -> FinishedModuleReplay.verify(replaceWordReload(good, 3), module));
  }

  // ------------------------------------------------------------ builders

  private static FinishedModuleReplay.MethodInfo info(int index,
      FinishedModuleReplay.InfoKind kind, String name, int formal) {
    return new FinishedModuleReplay.MethodInfo(index, kind, name, formal,
        0, 0, 0, 0, false);
  }

  private static FinishedModuleReplay.MethodInfo returnPoint(int index) {
    return new FinishedModuleReplay.MethodInfo(index,
        FinishedModuleReplay.InfoKind.RETURN_POINT, "w", 2, 0, 1, 0, 0, false);
  }

  private static FinishedModuleReplay.FinishedMethod workerMethod(
      FinishedModuleReplay.MethodInfo worker) {
    return new FinishedModuleReplay.FinishedMethod(BINDING, OWNER, "w",
        "(Lghcjvm/rts/Fiber;)I", "a".repeat(64), "b".repeat(64), 2, List.of(worker),
        List.of(new FinishedModuleReplay.LabelOp("w"),
            new FinishedModuleReplay.LdcIntOp(1),
            new FinishedModuleReplay.IReturnOp()));
  }

  private static List<FinishedModuleReplay.Op> ofConstruct(int worker, int action) {
    return List.of(
        new FinishedModuleReplay.LoadOp("aload", 0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.LdcIntOp(worker),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.InvokeOp("invokestatic",
            "ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"),
        new FinishedModuleReplay.StoreOp("astore", action));
  }

  private static List<FinishedModuleReplay.Op> guard(String label) {
    return List.of(
        new FinishedModuleReplay.DupOp(),
        new FinishedModuleReplay.LdcIntOp(-2),
        new FinishedModuleReplay.IAddOp(),
        new FinishedModuleReplay.IfEqOp(label),
        new FinishedModuleReplay.IReturnOp(),
        new FinishedModuleReplay.LabelOp(label),
        new FinishedModuleReplay.PopOp());
  }

  private static List<FinishedModuleReplay.Op> bankRef0() {
    return List.of(
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.FieldOp("getfield",
            "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.ArrayOp("aaload"));
  }

  private static FinishedModuleReplay.FinishedMethod entryWordChain(
      FinishedModuleReplay.MethodInfo worker) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>();
    code.add(new FinishedModuleReplay.LabelOp("b0"));
    code.addAll(ofConstruct(worker.index(), 7));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.LoadOp("aload", 0));
    code.add(new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"));
    code.add(new FinishedModuleReplay.LdcIntOp(3));
    code.add(new FinishedModuleReplay.ArrayOp("aaload"));
    code.add(new FinishedModuleReplay.InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.LoadOp("aload", 7));
    code.add(new FinishedModuleReplay.LoadOp("lload", 2));
    code.add(new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.Apply", "applyWord",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"));
    code.addAll(guard("b0g1"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.addAll(bankRef0());
    code.add(new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.Apply", "applyVoid",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"));
    code.add(new FinishedModuleReplay.IReturnOp());
    FinishedModuleReplay.MethodInfo entry =
        new FinishedModuleReplay.MethodInfo(0,
            FinishedModuleReplay.InfoKind.FUNCTION, "b0", 1, 0, 0, 0, 0, false);
    return new FinishedModuleReplay.FinishedMethod(BINDING, OWNER, "b0",
        "(Lghcjvm/rts/Fiber;)I", "a".repeat(64), "b".repeat(64), 8, List.of(entry), List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod entryRefWordChain(
      FinishedModuleReplay.MethodInfo worker) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>();
    code.add(new FinishedModuleReplay.LabelOp("b0"));
    code.addAll(ofConstruct(worker.index(), 7));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.LoadOp("aload", 0));
    code.add(new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"));
    code.add(new FinishedModuleReplay.LdcIntOp(3));
    code.add(new FinishedModuleReplay.ArrayOp("aaload"));
    code.add(new FinishedModuleReplay.InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.LoadOp("aload", 7));
    code.add(new FinishedModuleReplay.LoadOp("aload", 8));
    code.add(new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.Apply", "applyRef",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"));
    code.addAll(guard("b0g1"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.addAll(bankRef0());
    code.add(new FinishedModuleReplay.LoadOp("lload", 2));
    code.add(new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.Apply", "applyWord",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"));
    code.addAll(guard("b0g2"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.addAll(bankRef0());
    code.add(new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.Apply", "applyVoid",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"));
    code.add(new FinishedModuleReplay.IReturnOp());
    FinishedModuleReplay.MethodInfo entry =
        new FinishedModuleReplay.MethodInfo(0,
            FinishedModuleReplay.InfoKind.FUNCTION, "b0", 1, 0, 0, 0, 0, false);
    return new FinishedModuleReplay.FinishedMethod(BINDING, OWNER, "b0",
        "(Lghcjvm/rts/Fiber;)I", "a".repeat(64), "b".repeat(64), 9, List.of(entry), List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod forceShared(
      FinishedModuleReplay.MethodInfo worker) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>();
    code.add(new FinishedModuleReplay.LabelOp("b0"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.LdcIntOp(0));
    code.add(new FinishedModuleReplay.LdcIntOp(1));
    code.add(new FinishedModuleReplay.InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"));
    code.add(new FinishedModuleReplay.IfNeOp("b0ok"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "reserveFailed", "()I"));
    code.add(new FinishedModuleReplay.IReturnOp());
    code.add(new FinishedModuleReplay.LabelOp("b0ok"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"));
    code.add(new FinishedModuleReplay.PopOp());
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"));
    code.add(new FinishedModuleReplay.StoreOp("astore", 8));
    code.addAll(bankRef0());
    code.add(new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con$W1"));
    code.add(new FinishedModuleReplay.FieldOp("getfield",
        "ghcjvm.rts.Con$W1", "w0", "J"));
    code.add(new FinishedModuleReplay.StoreOp("lstore", 2));
    code.addAll(ofConstruct(worker.index(), 7));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.LoadOp("aload", 0));
    code.add(new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"));
    code.add(new FinishedModuleReplay.LdcIntOp(3));
    code.add(new FinishedModuleReplay.ArrayOp("aaload"));
    code.add(new FinishedModuleReplay.InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.LoadOp("aload", 7));
    code.add(new FinishedModuleReplay.LoadOp("aload", 8));
    code.add(new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.Apply", "applyRef",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"));
    code.addAll(guard("b0g1"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.addAll(bankRef0());
    code.add(new FinishedModuleReplay.LoadOp("lload", 2));
    code.add(new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.Apply", "applyWord",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"));
    code.addAll(guard("b0g2"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.addAll(bankRef0());
    code.add(new FinishedModuleReplay.InvokeOp("invokestatic",
        "ghcjvm.rts.Apply", "applyVoid",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"));
    code.add(new FinishedModuleReplay.IReturnOp());
    FinishedModuleReplay.MethodInfo force =
        new FinishedModuleReplay.MethodInfo(3,
            FinishedModuleReplay.InfoKind.RETURN_POINT, "b0", 1, 0, 1, 0, 1, false);
    return new FinishedModuleReplay.FinishedMethod(BINDING, OWNER, "b0",
        "(Lghcjvm/rts/Fiber;)I", "a".repeat(64), "b".repeat(64), 9, List.of(force), List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod straightShared(
      FinishedModuleReplay.MethodInfo worker,
      FinishedModuleReplay.FinishedMethod reserved) {
    List<FinishedModuleReplay.Op> tail = reserved.code().subList(13, reserved.code().size());
    List<FinishedModuleReplay.Op> code = new ArrayList<>();
    code.add(new FinishedModuleReplay.LabelOp("b0"));
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"));
    code.add(new FinishedModuleReplay.PopOp());
    code.addAll(tail);
    FinishedModuleReplay.MethodInfo force =
        new FinishedModuleReplay.MethodInfo(3,
            FinishedModuleReplay.InfoKind.RETURN_POINT, "b0", 1, 0, 1, 0, 1, false);
    return new FinishedModuleReplay.FinishedMethod(BINDING, OWNER, "b0",
        "(Lghcjvm/rts/Fiber;)I", "a".repeat(64), "b".repeat(64), 9, List.of(force), List.copyOf(code));
  }

  // ------------------------------------------------------------ mutations

  private static FinishedModuleReplay.FinishedMethod mutate(
      FinishedModuleReplay.FinishedMethod method, int at,
      FinishedModuleReplay.Op op) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(method.code());
    code.set(at, op);
    return withCode(method, code);
  }

  private static FinishedModuleReplay.FinishedMethod mutateOp(
      FinishedModuleReplay.FinishedMethod method,
      FinishedModuleReplay.Op from, FinishedModuleReplay.Op to) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(method.code());
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i).equals(from)) {
        code.set(i, to);
        break;
      }
    }
    return withCode(method, code);
  }

  private static FinishedModuleReplay.FinishedMethod insertAt(
      FinishedModuleReplay.FinishedMethod method, int at,
      FinishedModuleReplay.Op op) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(method.code());
    code.add(at, op);
    return withCode(method, code);
  }

  private static FinishedModuleReplay.FinishedMethod removeAt(
      FinishedModuleReplay.FinishedMethod method, int at) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(method.code());
    code.remove(at);
    return withCode(method, code);
  }

  private static FinishedModuleReplay.FinishedMethod replaceSlot(
      FinishedModuleReplay.FinishedMethod method, int from, int to, boolean word) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(method.code());
    for (int i = 0; i < code.size(); i++) {
      FinishedModuleReplay.Op op = code.get(i);
      if (word && op instanceof FinishedModuleReplay.StoreOp store
          && store.op().equals("lstore") && store.slot() == from) {
        code.set(i, new FinishedModuleReplay.StoreOp("lstore", to));
      } else if (word && op instanceof FinishedModuleReplay.LoadOp load
          && load.op().equals("lload") && load.slot() == from) {
        code.set(i, new FinishedModuleReplay.LoadOp("lload", to));
      } else if (!word && op instanceof FinishedModuleReplay.StoreOp store
          && store.op().equals("astore") && store.slot() == from) {
        code.set(i, new FinishedModuleReplay.StoreOp("astore", to));
      } else if (!word && op instanceof FinishedModuleReplay.LoadOp load
          && load.op().equals("aload") && load.slot() == from) {
        code.set(i, new FinishedModuleReplay.LoadOp("aload", to));
      }
    }
    return withCode(method, code);
  }

  private static FinishedModuleReplay.FinishedMethod replaceWordReload(
      FinishedModuleReplay.FinishedMethod method, int to) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(method.code());
    boolean done = false;
    for (int i = 0; i < code.size(); i++) {
      if (!done && code.get(i) instanceof FinishedModuleReplay.LoadOp load
          && load.op().equals("lload") && load.slot() == 2
          && i > 30) {
        code.set(i, new FinishedModuleReplay.LoadOp("lload", to));
        done = true;
      }
    }
    return withCode(method, code);
  }

  private static FinishedModuleReplay.FinishedMethod withCode(
      FinishedModuleReplay.FinishedMethod method, List<FinishedModuleReplay.Op> code) {
    return new FinishedModuleReplay.FinishedMethod(method.binding(), method.owner(),
        method.name(), method.descriptor(), method.docHash(), method.srcHash(),
        method.maxLocals(), method.infos(), List.copyOf(code));
  }

  private static void expectRefused(String label, Runnable action) {
    try {
      action.run();
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      return;
    }
    throw new AssertionError(label);
  }
}
