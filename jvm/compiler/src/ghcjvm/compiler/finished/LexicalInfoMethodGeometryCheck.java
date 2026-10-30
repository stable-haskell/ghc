// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.List;

/** Physical Info geometry controls for lexical thunk captures and resume saved banks. */
public final class LexicalInfoMethodGeometryCheck {
  private static final FinishedModuleReplay.Binding OWNER =
      new FinishedModuleReplay.Binding("binding", "main", ":Main", "main", "v", null, null);

  private LexicalInfoMethodGeometryCheck() {}

  public static void main(String[] args) {
    LexicalInfoContext captured = thunk(List.of(slot("x", LexicalInfoContext.Rep.INT),
        slot("y", LexicalInfoContext.Rep.LIFTED)));
    ModuleCodeWriter.validateLexicalMethodGeometry(captured,
        info(1, FinishedModuleReplay.InfoKind.THUNK, 2, 1, 1, 1, 1, true));
    pass("captured thunk geometry agrees");
    expectRefusal(() -> ModuleCodeWriter.validateLexicalMethodGeometry(captured,
        info(1, FinishedModuleReplay.InfoKind.THUNK, 1, 1, 1, 1, 1, true)),
        "thunk factory arity is pinned");
    expectRefusal(() -> ModuleCodeWriter.validateLexicalMethodGeometry(captured,
        info(1, FinishedModuleReplay.InfoKind.THUNK, 2, 0, 1, 1, 1, true)),
        "thunk incoming word geometry is pinned");
    expectRefusal(() -> ModuleCodeWriter.validateLexicalMethodGeometry(captured,
        info(1, FinishedModuleReplay.InfoKind.THUNK, 2, 1, 1, 1, 1, false)),
        "word captures require full width");

    LexicalInfoContext closed = thunk(List.of());
    ModuleCodeWriter.validateLexicalMethodGeometry(closed,
        info(1, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0, 0, 0, false));
    pass("closed thunk has zero capture geometry");

    LexicalInfoContext.Resume resume = new LexicalInfoContext.Resume(0,
        List.of(LexicalInfoContext.Rep.LIFTED),
        List.of(slot("a", LexicalInfoContext.Rep.INT), slot("b", LexicalInfoContext.Rep.INT),
            slot("c", LexicalInfoContext.Rep.LIFTED)));
    LexicalInfoContext resumeContext = new LexicalInfoContext(OWNER, List.of(1, 0),
        2, 2, resume, null);
    ModuleCodeWriter.validateLexicalMethodGeometry(resumeContext,
        info(2, FinishedModuleReplay.InfoKind.RETURN_POINT, 1, 0, 1, 2, 1, false));
    pass("resume mixed saved banks agree");
    expectRefusal(() -> ModuleCodeWriter.validateLexicalMethodGeometry(resumeContext,
        info(2, FinishedModuleReplay.InfoKind.RETURN_POINT, 1, 0, 1, 1, 2, false)),
        "resume saved bank order is pinned");
    expectRefusal(() -> ModuleCodeWriter.validateLexicalMethodGeometry(resumeContext,
        info(2, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1, 2, 1, false)),
        "resume kind is pinned");

    LexicalInfoContext publicTailResume = new LexicalInfoContext(OWNER, List.of(1),
        2, 2, new LexicalInfoContext.Resume(0, List.of(LexicalInfoContext.Rep.LIFTED), List.of()), null);
    List<FinishedModuleReplay.FinishedMethod> methods = List.of(
        method(0, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0, 0, 0, false),
        method(1, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0, 0, 0, false),
        method(2, FinishedModuleReplay.InfoKind.RETURN_POINT, 1, 0, 1, 0, 0, false));
    List<LexicalInfoContext> contexts = List.of(closed, publicTailResume);
    check(LexicalInfoContext.publicEntryIndices(contexts, methods).get(OWNER) == 0,
        "public updatable THUNK primary distinguished from private THUNK rows");
    check(LexicalInfoContext.methodPositions(contexts, methods).equals(java.util.Set.of(1, 2)),
        "lexical THUNK and resume methods excluded from public rows");
    pass("public THUNK owner join distinguishes lexical methods");
    expectRefusal(() -> LexicalInfoContext.publicEntryIndices(contexts, List.of(
        methods.get(1), methods.get(2))), "missing public owner method refuses");
    expectRefusal(() -> LexicalInfoContext.publicEntryIndices(contexts, List.of(
        methods.get(0), methods.get(1), methods.get(2),
        method(3, FinishedModuleReplay.InfoKind.FUNCTION, 0, 0, 0, 0, 0, false))),
        "ambiguous public owner method refuses");
    System.out.println("PASS 12 lexical method geometry and owner join checks");
  }

  private static LexicalInfoContext thunk(List<LexicalInfoContext.Slot> captures) {
    PrivateInfoContext.LocalKey local =
        new PrivateInfoContext.LocalKey("binding", "v", "thunk", 3, null);
    return new LexicalInfoContext(OWNER, List.of(0), 1, 1,
        new LexicalInfoContext.Thunk(local, 0, captures), null);
  }

  private static LexicalInfoContext.Slot slot(String name, LexicalInfoContext.Rep rep) {
    return new LexicalInfoContext.Slot(
        new PrivateInfoContext.LocalKey("binding", "v", name, name.hashCode() & 0x7fffffff, null),
        rep);
  }

  private static FinishedModuleReplay.MethodInfo info(int label,
      FinishedModuleReplay.InfoKind kind, int formal, int incomingW, int incomingR,
      int savedW, int savedR, boolean fullWidth) {
    return new FinishedModuleReplay.MethodInfo(
        label, kind, "b" + label, formal, incomingW, incomingR, savedW, savedR, fullWidth);
  }

  private static FinishedModuleReplay.FinishedMethod method(int label,
      FinishedModuleReplay.InfoKind kind, int formal, int incomingW, int incomingR,
      int savedW, int savedR, boolean fullWidth) {
    return new FinishedModuleReplay.FinishedMethod(OWNER, "hs/main/Main", "b" + label,
        "(Lghcjvm/rts/Fiber;)I", "a".repeat(64), "b".repeat(64), 2,
        List.of(info(label, kind, formal, incomingW, incomingR, savedW, savedR, fullWidth)),
        List.of(new FinishedModuleReplay.LdcIntOp(0), new FinishedModuleReplay.IReturnOp()));
  }

  private static void check(boolean condition, String label) {
    if (!condition) throw new AssertionError(label);
  }

  private static void expectRefusal(Runnable action, String label) {
    try {
      action.run();
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      return;
    }
    throw new AssertionError(label);
  }

  private static void pass(String label) { System.out.println("PASS " + label); }
}
