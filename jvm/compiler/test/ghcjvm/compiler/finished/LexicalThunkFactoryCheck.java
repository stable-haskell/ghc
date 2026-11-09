// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.List;

/**
 * Lexical Thunk factory replay checks: strict zero-capture
 * {@code Thunk(Info)} plus the three small-capture factories
 * ({@code ofRef1}, {@code ofWord1}, {@code ofWord1Ref1}).
 * Mirrors {@code FinishedMethod.checkStrictThunk} and
 * {@code checkFactoryThunk}: exact allocation windows, private Thunk
 * provenance, lane geometry, and array-slot staging exemptions.
 * Malformed windows refuse fail-closed.
 */
public final class LexicalThunkFactoryCheck {
  private LexicalThunkFactoryCheck() {}

  private static final FinishedModuleReplay.Binding BINDING =
      new FinishedModuleReplay.Binding("binding", "u", "M", "v", "v", null, null);
  private static final String OWNER = "hs/u/M";

  public static void main(String[] args) {
    checkStrictPositive();
    checkStrictRefusals();
    checkOfRef1Positive();
    checkOfRef1Refusals();
    checkOfWord1Positive();
    checkOfWord1Refusals();
    checkOfWord1Ref1Positive();
    checkOfWord1Ref1Refusals();
    System.out.println("PASS lexical Thunk factories (strict plus 3 small-capture shapes)");
  }

  private static void checkStrictPositive() {
    List<LexicalInfoContext> contexts = List.of(strictTarget());
    List<FinishedModuleReplay.FinishedMethod> methods =
        List.of(strictCaller(), strictTargetMethod());
    LexicalFinishedChecks.verifyModule(methods, contexts, List.of(), List.of());
    FinishedModuleReplay.verify(methods.get(0), methods, List.of(), contexts,
        List.of(), List.of());
    expectRefused("strict factory result is covered",
        () -> LexicalFinishedChecks.verifyModule(methods, List.of(), List.of(), List.of()));
  }

  private static void checkStrictRefusals() {
    List<LexicalInfoContext> contexts = List.of(strictTarget());
    List<FinishedModuleReplay.FinishedMethod> base =
        List.of(strictCaller(), strictTargetMethod());
    // Dangling: retarget at an undeclared row.
    expectRefused("strict dangling target refuses",
        () -> LexicalFinishedChecks.verifyModule(
            List.of(retarget(base.get(0), 9), base.get(1)), contexts, List.of(), List.of()));
    // Non-private geometry: retarget at the caller's own row (not after).
    expectRefused("strict forward-missing target refuses",
        () -> LexicalFinishedChecks.verifyModule(
            List.of(retarget(base.get(0), 0), base.get(1)), contexts, List.of(), List.of()));
    // Windowless: replace dup with pop.
    expectRefused("strict windowless allocation refuses",
        () -> LexicalFinishedChecks.verifyModule(
            List.of(mutate(base.get(0), 11, new FinishedModuleReplay.PopOp()), base.get(1)),
            contexts, List.of(), List.of()));
  }

  private static void checkOfRef1Positive() {
    List<LexicalInfoContext> contexts = List.of(ref1Target());
    List<FinishedModuleReplay.FinishedMethod> methods =
        List.of(ref1Caller(), ref1TargetMethod());
    LexicalFinishedChecks.verifyModule(methods, contexts, List.of(), List.of());
    FinishedModuleReplay.verify(methods.get(0), methods, List.of(), contexts,
        List.of(), List.of());
  }

  private static void checkOfRef1Refusals() {
    List<LexicalInfoContext> contexts = List.of(ref1Target());
    List<FinishedModuleReplay.FinishedMethod> base =
        List.of(ref1Caller(), ref1TargetMethod());
    expectRefused("ofRef1 unstaged reference refuses",
        () -> LexicalFinishedChecks.verifyModule(
            List.of(mutate(base.get(0), 16,
                new FinishedModuleReplay.LoadOp("aload", 9)), base.get(1)),
            contexts, List.of(), List.of()));
    expectRefused("ofRef1 wrong lane target refuses",
        () -> LexicalFinishedChecks.verifyModule(
            List.of(base.get(0), word1TargetMethod()), contexts, List.of(), List.of()));
  }

  private static void checkOfWord1Positive() {
    List<LexicalInfoContext> contexts = List.of(word1Target());
    List<FinishedModuleReplay.FinishedMethod> methods =
        List.of(word1Caller(), word1TargetMethod());
    LexicalFinishedChecks.verifyModule(methods, contexts, List.of(), List.of());
    FinishedModuleReplay.verify(methods.get(0), methods, List.of(), contexts,
        List.of(), List.of());
  }

  private static void checkOfWord1Refusals() {
    List<LexicalInfoContext> contexts = List.of(word1Target());
    List<FinishedModuleReplay.FinishedMethod> base =
        List.of(word1Caller(), word1TargetMethod());
    expectRefused("ofWord1 non-load word value refuses",
        () -> LexicalFinishedChecks.verifyModule(
            List.of(mutate(base.get(0), 14,
                new FinishedModuleReplay.LdcLongOp(7L)), base.get(1)),
            contexts, List.of(), List.of()));
  }

  private static void checkOfWord1Ref1Positive() {
    List<LexicalInfoContext> contexts = List.of(word1Ref1Target());
    List<FinishedModuleReplay.FinishedMethod> methods =
        List.of(word1Ref1Caller(), word1Ref1TargetMethod());
    LexicalFinishedChecks.verifyModule(methods, contexts, List.of(), List.of());
    FinishedModuleReplay.verify(methods.get(0), methods, List.of(), contexts,
        List.of(), List.of());
  }

  private static void checkOfWord1Ref1Refusals() {
    List<LexicalInfoContext> contexts = List.of(word1Ref1Target());
    List<FinishedModuleReplay.FinishedMethod> base =
        List.of(word1Ref1Caller(), word1Ref1TargetMethod());
    expectRefused("ofWord1Ref1 mismatched geometry refuses",
        () -> LexicalFinishedChecks.verifyModule(
            List.of(base.get(0), ref1TargetMethod()), contexts, List.of(), List.of()));
    expectRefused("ofWord1Ref1 stray factory refuses",
        () -> LexicalFinishedChecks.verifyModule(
            List.of(append(base.get(0),
                new FinishedModuleReplay.InvokeOp("invokestatic",
                    "ghcjvm.rts.Thunk", "ofRef1",
                    "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;")),
                base.get(1)),
            contexts, List.of(), List.of()));
  }

  // ------------------------------------------------------------ fixtures

  private static List<FinishedModuleReplay.Op> reservation(String label) {
    return List.of(
        new FinishedModuleReplay.LabelOp(label),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "reserve", "(II)Z"),
        new FinishedModuleReplay.IfNeOp(label + "ok"),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "reserveFailed", "()I"),
        new FinishedModuleReplay.IReturnOp(),
        new FinishedModuleReplay.LabelOp(label + "ok"));
  }

  private static FinishedModuleReplay.MethodInfo info(int index,
      FinishedModuleReplay.InfoKind kind, String name, int formal,
      int inW, int inR, int savedW, int savedR, boolean fullWidth) {
    return new FinishedModuleReplay.MethodInfo(index, kind, name, formal,
        inW, inR, savedW, savedR, fullWidth);
  }

  private static FinishedModuleReplay.FinishedMethod caller(String name, int index,
      int maxLocals, List<FinishedModuleReplay.Op> tail) {
    List<FinishedModuleReplay.Op> code = new java.util.ArrayList<>(reservation(name));
    code.addAll(tail);
    code.add(new FinishedModuleReplay.LdcIntOp(2));
    code.add(new FinishedModuleReplay.IReturnOp());
    return new FinishedModuleReplay.FinishedMethod(BINDING, OWNER, name,
        "(Lghcjvm/rts/Fiber;)I", "a".repeat(64), "b".repeat(64), maxLocals,
        List.of(info(index, FinishedModuleReplay.InfoKind.FUNCTION, name, 1, 0, 0, 0, 0, false)),
        List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod target(String name, int index,
      FinishedModuleReplay.InfoKind kind, int formal, int inW, int inR,
      int savedW, int savedR, boolean fullWidth, int maxLocals) {
    List<FinishedModuleReplay.Op> code = new java.util.ArrayList<>(reservation(name));
    code.add(new FinishedModuleReplay.LdcIntOp(2));
    code.add(new FinishedModuleReplay.IReturnOp());
    return new FinishedModuleReplay.FinishedMethod(BINDING, OWNER, name,
        "(Lghcjvm/rts/Fiber;)I", "a".repeat(64), "b".repeat(64), maxLocals,
        List.of(info(index, kind, name, formal, inW, inR, savedW, savedR, fullWidth)),
        List.copyOf(code));
  }

  private static LexicalInfoContext.Thunk thunkRole(List<LexicalInfoContext.Slot> captures) {
    return new LexicalInfoContext.Thunk(
        new PrivateInfoContext.LocalKey("binding", "v", "t", 0, null), 0, captures);
  }

  private static LexicalInfoContext.Slot slot(String name, LexicalInfoContext.Rep rep) {
    return new LexicalInfoContext.Slot(
        new PrivateInfoContext.LocalKey("binding", "v", name, 0, null), rep);
  }

  private static LexicalInfoContext strictTarget() {
    return new LexicalInfoContext(BINDING, List.of(0), 1, 1, thunkRole(List.of()), null);
  }

  private static FinishedModuleReplay.FinishedMethod strictCaller() {
    return caller("b0", 0, 4, List.of(
        new FinishedModuleReplay.NewOp("ghcjvm.rts.Thunk"),
        new FinishedModuleReplay.DupOp(),
        new FinishedModuleReplay.LoadOp("aload", 0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.LdcIntOp(1),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.InvokeOp("invokespecial",
            "ghcjvm.rts.Thunk", "<init>", "(Lghcjvm/rts/Info;)V"),
        new FinishedModuleReplay.StoreOp("astore", 2)));
  }

  private static FinishedModuleReplay.FinishedMethod strictTargetMethod() {
    return target("b1", 1, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0, 0, 0, false, 2);
  }

  private static LexicalInfoContext ref1Target() {
    return new LexicalInfoContext(BINDING, List.of(0), 1, 1,
        thunkRole(List.of(slot("r", LexicalInfoContext.Rep.LIFTED))), null);
  }

  private static FinishedModuleReplay.FinishedMethod ref1Caller() {
    return caller("b0", 0, 5, List.of(
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.StoreOp("astore", 3),
        new FinishedModuleReplay.LoadOp("aload", 0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.LdcIntOp(1),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.LoadOp("aload", 3),
        new FinishedModuleReplay.InvokeOp("invokestatic",
            "ghcjvm.rts.Thunk", "ofRef1",
            "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;"),
        new FinishedModuleReplay.StoreOp("astore", 2)));
  }

  private static FinishedModuleReplay.FinishedMethod ref1TargetMethod() {
    return target("b1", 1, FinishedModuleReplay.InfoKind.THUNK, 1, 0, 1, 0, 1, false, 3);
  }

  private static LexicalInfoContext word1Target() {
    return new LexicalInfoContext(BINDING, List.of(0), 1, 1,
        thunkRole(List.of(slot("w", LexicalInfoContext.Rep.INT))), null);
  }

  private static FinishedModuleReplay.FinishedMethod word1Caller() {
    return caller("b0", 0, 5, List.of(
        new FinishedModuleReplay.LoadOp("aload", 0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.LdcIntOp(1),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.LoadOp("lload", 2),
        new FinishedModuleReplay.InvokeOp("invokestatic",
            "ghcjvm.rts.Thunk", "ofWord1",
            "(Lghcjvm/rts/Info;J)Lghcjvm/rts/Thunk;"),
        new FinishedModuleReplay.StoreOp("astore", 4)));
  }

  private static FinishedModuleReplay.FinishedMethod word1TargetMethod() {
    return target("b1", 1, FinishedModuleReplay.InfoKind.THUNK, 1, 1, 0, 1, 0, true, 4);
  }

  private static LexicalInfoContext word1Ref1Target() {
    return new LexicalInfoContext(BINDING, List.of(0), 1, 1,
        thunkRole(List.of(slot("w", LexicalInfoContext.Rep.INT),
            slot("r", LexicalInfoContext.Rep.LIFTED))), null);
  }

  private static FinishedModuleReplay.FinishedMethod word1Ref1Caller() {
    return caller("b0", 0, 6, List.of(
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.StoreOp("astore", 4),
        new FinishedModuleReplay.LoadOp("aload", 0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.LdcIntOp(1),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.LoadOp("lload", 2),
        new FinishedModuleReplay.LoadOp("aload", 4),
        new FinishedModuleReplay.InvokeOp("invokestatic",
            "ghcjvm.rts.Thunk", "ofWord1Ref1",
            "(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;"),
        new FinishedModuleReplay.StoreOp("astore", 5)));
  }

  private static FinishedModuleReplay.FinishedMethod word1Ref1TargetMethod() {
    return target("b1", 1, FinishedModuleReplay.InfoKind.THUNK, 2, 1, 1, 1, 1, true, 4);
  }

  private static FinishedModuleReplay.FinishedMethod retarget(
      FinishedModuleReplay.FinishedMethod method, int target) {
    List<FinishedModuleReplay.Op> code = new java.util.ArrayList<>(method.code());
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.LdcIntOp ldc && ldc.value() == 1) {
        code.set(i, new FinishedModuleReplay.LdcIntOp(target));
        break;
      }
    }
    return withCode(method, code);
  }

  private static FinishedModuleReplay.FinishedMethod mutate(
      FinishedModuleReplay.FinishedMethod method, int at,
      FinishedModuleReplay.Op op) {
    List<FinishedModuleReplay.Op> code = new java.util.ArrayList<>(method.code());
    code.set(at, op);
    return withCode(method, code);
  }

  private static FinishedModuleReplay.FinishedMethod append(
      FinishedModuleReplay.FinishedMethod method, FinishedModuleReplay.Op op) {
    List<FinishedModuleReplay.Op> code = new java.util.ArrayList<>(method.code());
    code.add(code.size() - 2, op);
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
