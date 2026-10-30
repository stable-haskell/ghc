// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Json;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/** Replays a source-projected method stream through the algebraic physical-method gate. */
public final class AlgebraicFinishedChecksCheck {
  private static final String DOC_SHA256 = "6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e";
  private static final String SOURCE_SHA256 = "99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6";
  private AlgebraicFinishedChecksCheck() {}

  public static void main(String[] args) throws IOException {
    if (args.length != 2) {
      throw new IllegalArgumentException("usage: AlgebraicFinishedChecksCheck methods.json request.json");
    }
    List<AlgebraicInfoContext> contexts = AlgebraicInfoContext.parse(
        ModuleEnvelopeMain.EnvelopeJson.parse(Files.readString(
            Path.of("tests/e2e/fixtures/upstream-cgrun007/algebraic-infos.json"))));
    Object parsed = ModuleEnvelopeMain.EnvelopeJson.parse(Files.readString(Path.of(args[0])));
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(parsed, "methods");
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(rows.size());
    for (Object row : rows) {
      FinishedModuleReplay.FinishedMethod method = FinishedModuleReplay.decode(Json.render(row));
      require(method.docHash().equals(DOC_SHA256) && method.srcHash().equals(SOURCE_SHA256),
          "actual method stream provenance is not bound to the pinned cgrun007 inputs");
      methods.add(method);
    }
    Map<String, Object> request = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.parse(Files.readString(Path.of(args[1]))), "request");
    require(DOC_SHA256.equals(request.get("doc_sha256"))
            && SOURCE_SHA256.equals(request.get("source_sha256")),
        "actual native request is not bound to the pinned cgrun007 source and JSTG");
    List<ConstructorLayoutContext> layouts = constructorLayouts(request.get("constructors"));
    AlgebraicFinishedChecks.verifyModule(methods, contexts, layouts);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      FinishedModuleReplay.verify(method, methods, List.of(), List.of(), List.of(), layouts, contexts);
    }
    int shiftedBy = 17;
    List<AlgebraicInfoContext> shiftedContexts = shiftContexts(contexts, shiftedBy);
    List<FinishedModuleReplay.FinishedMethod> shiftedMethods = shiftMethods(methods, shiftedBy);
    AlgebraicFinishedChecks.verifyModule(shiftedMethods, shiftedContexts, layouts);
    refuseMutation(methods, contexts, 1, op -> op instanceof FinishedModuleReplay.LdcIntOp ldc
        && ldc.value() == 4, new FinishedModuleReplay.LdcIntOp(3),
        "branch reservation refuses a reduced root budget");
    refuseMutation(methods, contexts, 2, op -> op instanceof FinishedModuleReplay.LdcIntOp ldc
        && ldc.value() == 5, new FinishedModuleReplay.LdcIntOp(6),
        "local thunk allocation refuses a substituted private Info");
    refuseBranchMutation(methods, contexts, layouts, 1, BranchMutation.DOUBLE_ARM_POP_BEFORE_RESERVE,
        "double-field pop before reserve is refused");
    refuseBranchMutation(methods, contexts, layouts, 1, BranchMutation.SINGLE_POP_IN_DOUBLE_ARM,
        "single-field pop moved into double-field arm is refused");
    refuseBranchMutation(methods, contexts, layouts, 1, BranchMutation.BACKEDGE_TO_ENTRY,
        "jump back to algebraic resume entry is refused");
    refuseBranchMutation(methods, contexts, layouts, 1, BranchMutation.WRONG_TAG,
        "wrong source tag comparison is refused");
    refuseInfoPlacement(methods, contexts);
    refuseDuplicateInfoIndex(methods, contexts);
    refuseForeignOwnerBinding(methods, contexts);
    refuseBranchArmInfo(methods, contexts);
    refuseMutation(methods, contexts, 0, op -> op instanceof FinishedModuleReplay.LdcIntOp ldc
        && ldc.value() == 0, new FinishedModuleReplay.LdcIntOp(9),
        "entry static words refuse a substituted reserve word");
    refuseResumeReadyAlias(methods, contexts);
    refuseResumeReadyEntry(methods, contexts);
    System.out.println("PASS source-owned algebraic method checks, shifted-global-base projection, and 13 negative controls");
  }

  private static List<ConstructorLayoutContext> constructorLayouts(Object value) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, "request.constructors");
    List<ConstructorLayoutContext> layouts = new ArrayList<>(rows.size());
    for (int i = 0; i < rows.size(); i++) {
      String where = "request.constructors[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), where);
      Map<String, Object> rawId = ModuleEnvelopeMain.EnvelopeJson.obj(row.get("id"), where + ".id");
      FinishedModuleReplay.Binding id = new FinishedModuleReplay.Binding(
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("entity"), where + ".id.entity"),
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("unit"), where + ".id.unit"),
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("module"), where + ".id.module"),
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("name"), where + ".id.name"),
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("ns"), where + ".id.ns"),
          rawId.containsKey("ord")
              ? ModuleEnvelopeMain.EnvelopeJson.num(rawId.get("ord"), where + ".id.ord") : null,
          rawId.containsKey("parent")
              ? ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("parent"), where + ".id.parent") : null);
      List<String> fieldReps = ModuleEnvelopeMain.EnvelopeJson.arr(
          row.get("field_reps"), where + ".field_reps").stream()
          .map(rep -> ModuleEnvelopeMain.EnvelopeJson.str(rep, where + ".field_reps[]"))
          .toList();
      layouts.add(new ConstructorLayoutContext(id,
          ModuleEnvelopeMain.EnvelopeJson.num(row.get("tag"), where + ".tag"), fieldReps));
    }
    return List.copyOf(layouts);
  }

  private static void refuseMutation(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts, int methodPosition,
      java.util.function.Predicate<FinishedModuleReplay.Op> match,
      FinishedModuleReplay.Op replacement, String label) {
    FinishedModuleReplay.FinishedMethod original = methods.get(methodPosition);
    List<FinishedModuleReplay.Op> code = new ArrayList<>(original.code());
    int at = -1;
    for (int i = 0; i < code.size(); i++) {
      if (match.test(code.get(i))) { at = i; break; }
    }
    require(at >= 0, "negative control target is absent: " + label);
    code.set(at, replacement);
    List<FinishedModuleReplay.FinishedMethod> changed = new ArrayList<>(methods);
    changed.set(methodPosition, new FinishedModuleReplay.FinishedMethod(original.binding(),
        original.owner(), original.name(), original.descriptor(), original.docHash(),
        original.srcHash(), original.maxLocals(), original.infos(), code));
    boolean refused = false;
    try {
      AlgebraicFinishedChecks.verifyModule(changed, contexts);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    require(refused, label);
  }

  /** Owner method name and Info index must agree with the source row. */
  private static void refuseInfoPlacement(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts) {
    FinishedModuleReplay.FinishedMethod outer = methods.get(2);
    FinishedModuleReplay.MethodInfo info = outer.infos().getFirst();
    FinishedModuleReplay.MethodInfo moved = new FinishedModuleReplay.MethodInfo(9,
        info.kind(), "b9", info.formalArity(), info.incomingW(), info.incomingR(),
        info.savedW(), info.savedR(), info.captureWordsFullWidth());
    List<FinishedModuleReplay.FinishedMethod> changed = new ArrayList<>(methods);
    changed.set(2, new FinishedModuleReplay.FinishedMethod(outer.binding(),
        outer.owner(), "b4", outer.descriptor(), outer.docHash(),
        outer.srcHash(), outer.maxLocals(), List.of(moved), outer.code()));
    refuseChanged(changed, contexts, "Info placement mismatch vs source table is refused");
  }

  /** One Info index belongs to exactly one physical method. */
  private static void refuseDuplicateInfoIndex(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts) {
    List<FinishedModuleReplay.FinishedMethod> changed = new ArrayList<>(methods);
    changed.add(methods.get(2));
    refuseChanged(changed, contexts, "duplicate info index is refused");
  }

  /** A source Info index on a foreign binding is not source-owned. */
  private static void refuseForeignOwnerBinding(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts) {
    FinishedModuleReplay.FinishedMethod outer = methods.get(2);
    FinishedModuleReplay.Binding leaf = new FinishedModuleReplay.Binding(
        "binding", "main", "Main", "Foreign", "v", null, null);
    List<FinishedModuleReplay.FinishedMethod> changed = new ArrayList<>(methods);
    changed.set(2, new FinishedModuleReplay.FinishedMethod(leaf,
        outer.owner(), outer.name(), outer.descriptor(), outer.docHash(),
        outer.srcHash(), outer.maxLocals(), outer.infos(), outer.code()));
    refuseChanged(changed, contexts, "non-source owner binding is refused");
  }

  /** A branch-arm interior index is never a method-level Info. */
  private static void refuseBranchArmInfo(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts) {
    FinishedModuleReplay.FinishedMethod child = methods.get(3);
    FinishedModuleReplay.MethodInfo info = child.infos().getFirst();
    FinishedModuleReplay.MethodInfo arm = new FinishedModuleReplay.MethodInfo(7,
        info.kind(), "b7", info.formalArity(), info.incomingW(), info.incomingR(),
        info.savedW(), info.savedR(), info.captureWordsFullWidth());
    List<FinishedModuleReplay.FinishedMethod> changed = new ArrayList<>(methods);
    changed.set(3, new FinishedModuleReplay.FinishedMethod(child.binding(),
        child.owner(), "b7", child.descriptor(), child.docHash(),
        child.srcHash(), child.maxLocals(), List.of(arm), child.code()));
    refuseChanged(changed, contexts, "branch-arm Info as method Info is refused");
  }

  private static void refuseChanged(List<FinishedModuleReplay.FinishedMethod> changed,
      List<AlgebraicInfoContext> contexts, String label) {
    boolean refused = false;
    try {
      AlgebraicFinishedChecks.verifyModule(changed, contexts);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    require(refused, label);
  }

  /** Reserve-ready aliasing a dispatch arm must refuse with FinishedRefused, never a raw Set duplicate. */
  private static void refuseResumeReadyAlias(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts) {
    FinishedModuleReplay.FinishedMethod resume = methods.get(1);
    String leaf = dispatchIfEqTarget(resume.code());
    int readyAt = reserveReadyAt(resume);
    require(readyAt >= 0, "reserve ready is present for alias control");
    List<FinishedModuleReplay.Op> code = new ArrayList<>(resume.code());
    code.set(readyAt, new FinishedModuleReplay.IfNeOp(leaf));
    List<FinishedModuleReplay.FinishedMethod> changed = new ArrayList<>(methods);
    changed.set(1, new FinishedModuleReplay.FinishedMethod(resume.binding(),
        resume.owner(), resume.name(), resume.descriptor(), resume.docHash(),
        resume.srcHash(), resume.maxLocals(), resume.infos(), code));
    try {
      AlgebraicFinishedChecks.verifyModule(changed, contexts);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      return;
    } catch (IllegalArgumentException uncontrolled) {
      throw new AssertionError(
          "reserve-ready alias escaped as uncontrolled IllegalArgumentException, not FinishedRefused");
    }
    throw new AssertionError("reserve-ready alias of a dispatch arm is refused");
  }

  /** Reserve-ready targeting the entry must refuse with FinishedRefused. */
  private static void refuseResumeReadyEntry(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts) {
    FinishedModuleReplay.FinishedMethod resume = methods.get(1);
    int readyAt = reserveReadyAt(resume);
    require(readyAt >= 0, "reserve ready is present for entry control");
    List<FinishedModuleReplay.Op> code = new ArrayList<>(resume.code());
    code.set(readyAt, new FinishedModuleReplay.IfNeOp(resume.name()));
    List<FinishedModuleReplay.FinishedMethod> changed = new ArrayList<>(methods);
    changed.set(1, new FinishedModuleReplay.FinishedMethod(resume.binding(),
        resume.owner(), resume.name(), resume.descriptor(), resume.docHash(),
        resume.srcHash(), resume.maxLocals(), resume.infos(), code));
    try {
      AlgebraicFinishedChecks.verifyModule(changed, contexts);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      return;
    } catch (IllegalArgumentException uncontrolled) {
      throw new AssertionError(
          "reserve-ready entry target escaped as uncontrolled IllegalArgumentException, not FinishedRefused");
    }
    throw new AssertionError("reserve-ready entry target is refused");
  }

  /** Source-derived single-field arm: the first IfEq target read from the code. */
  private static String dispatchIfEqTarget(List<FinishedModuleReplay.Op> code) {
    for (FinishedModuleReplay.Op op : code) {
      if (op instanceof FinishedModuleReplay.IfEqOp ifEq) return ifEq.target();
    }
    throw new AssertionError("dispatch ifeq is absent");
  }

  /** Position of the reserve-ready IfNe following reserveCurrentSegment. */
  private static int reserveReadyAt(FinishedModuleReplay.FinishedMethod method) {
    List<FinishedModuleReplay.Op> code = method.code();
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.name().equals("reserveCurrentSegment")) {
        if (i + 1 < code.size() && code.get(i + 1) instanceof FinishedModuleReplay.IfNeOp) return i + 1;
        return -1;
      }
    }
    return -1;
  }

  private enum BranchMutation { DOUBLE_ARM_POP_BEFORE_RESERVE, SINGLE_POP_IN_DOUBLE_ARM, BACKEDGE_TO_ENTRY, WRONG_TAG }

  /** Source-derived double-field arm: the dispatch Goto target read from the code. */
  private static String dispatchGotoTarget(List<FinishedModuleReplay.Op> code) {
    for (FinishedModuleReplay.Op op : code) {
      if (op instanceof FinishedModuleReplay.GotoOp goTo) return goTo.target();
    }
    throw new AssertionError("dispatch goto is absent");
  }

  private static void refuseBranchMutation(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts, List<ConstructorLayoutContext> layouts,
      int methodPosition, BranchMutation mutation,
      String label) {
    FinishedModuleReplay.FinishedMethod original = methods.get(methodPosition);
    List<FinishedModuleReplay.Op> code = new ArrayList<>(original.code());
    int firstPop = -1, secondPop = -1, reserve = -1;
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call && call.name().equals("popR")) {
        if (firstPop < 0) firstPop = i; else secondPop = i;
      }
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.name().equals("reserveCurrentSegment")) reserve = i;
    }
    switch (mutation) {
      case DOUBLE_ARM_POP_BEFORE_RESERVE -> {
        require(secondPop >= 0 && reserve >= 0, "double-field pop/reserve targets are present");
        FinishedModuleReplay.Op pop = code.remove(secondPop);
        code.add(reserve, pop);
      }
      case SINGLE_POP_IN_DOUBLE_ARM -> {
        require(firstPop >= 0 && secondPop >= 0, "both source arm pops are present");
        FinishedModuleReplay.Op leaf = code.remove(firstPop);
        int branchLabel = code.indexOf(new FinishedModuleReplay.LabelOp(dispatchGotoTarget(code)));
        require(branchLabel >= 0, "double-field source label is present");
        code.add(branchLabel + 1, leaf);
      }
      case BACKEDGE_TO_ENTRY -> {
        String branchArm = dispatchGotoTarget(code);
        int jump = -1;
        for (int i = 0; i < code.size(); i++) {
          if (code.get(i).equals(new FinishedModuleReplay.GotoOp(branchArm))) { jump = i; break; }
        }
        require(jump >= 0, "double-field selector jump is present");
        code.set(jump, new FinishedModuleReplay.GotoOp(original.name()));
      }
      case WRONG_TAG -> {
        long leafTag = AlgebraicFinishedChecks.singleFieldLayout(layouts, contexts.getFirst().owner()).tag();
        long twoFieldTag = AlgebraicFinishedChecks.doubleFieldLayout(layouts, contexts.getFirst().owner()).tag();
        long replacement = twoFieldTag != leafTag ? twoFieldTag : leafTag + 1;
        int tag = -1;
        for (int i = 0; i < code.size(); i++) {
          if (code.get(i) instanceof FinishedModuleReplay.LdcLongOp ldc && ldc.value() == leafTag) {
            tag = i; break;
          }
        }
        require(tag >= 0, "single-field tag comparison is present");
        code.set(tag, new FinishedModuleReplay.LdcLongOp(replacement));
      }
    }
    List<FinishedModuleReplay.FinishedMethod> changed = new ArrayList<>(methods);
    changed.set(methodPosition, new FinishedModuleReplay.FinishedMethod(original.binding(),
        original.owner(), original.name(), original.descriptor(), original.docHash(),
        original.srcHash(), original.maxLocals(), original.infos(), code));
    boolean refused = false;
    try { AlgebraicFinishedChecks.verifyModule(changed, contexts, layouts); }
    catch (FinishedModuleReplay.FinishedRefused expected) { refused = true; }
    require(refused, label);
  }

  private static List<AlgebraicInfoContext> shiftContexts(
      List<AlgebraicInfoContext> contexts, int delta) {
    return contexts.stream().map(context -> {
      AlgebraicInfoContext.Role role = context.role();
      if (role instanceof AlgebraicInfoContext.Resume resume) {
        role = new AlgebraicInfoContext.Resume(resume.entryLabel() + delta,
            resume.incoming(), resume.saved());
      }
      return new AlgebraicInfoContext(context.owner(), context.label() + delta,
          context.infoIndex() + delta, context.path(), role);
    }).toList();
  }

  /** Shifts emitted Info labels and their exact owner.info[] loads, preserving unrelated constants. */
  private static List<FinishedModuleReplay.FinishedMethod> shiftMethods(
      List<FinishedModuleReplay.FinishedMethod> methods, int delta) {
    List<FinishedModuleReplay.FinishedMethod> shifted = new ArrayList<>(methods.size());
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      List<FinishedModuleReplay.MethodInfo> infos = method.infos().stream().map(info ->
          new FinishedModuleReplay.MethodInfo(info.index() + delta, info.kind(),
              "b" + (info.index() + delta), info.formalArity(), info.incomingW(), info.incomingR(),
              info.savedW(), info.savedR(), info.captureWordsFullWidth())).toList();
      List<FinishedModuleReplay.Op> code = new ArrayList<>(method.code());
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof FinishedModuleReplay.LdcIntOp ldc && i > 0
            && code.get(i - 1) instanceof FinishedModuleReplay.FieldOp field
            && field.op().equals("getfield") && field.owner().equals(method.owner())
            && field.name().equals("infos")) {
          code.set(i, new FinishedModuleReplay.LdcIntOp(ldc.value() + delta));
        } else if (code.get(i) instanceof FinishedModuleReplay.LabelOp label
            && label.name().equals(method.name())) {
          code.set(i, new FinishedModuleReplay.LabelOp("b" + (method.infos().getFirst().index() + delta)));
        }
      }
      shifted.add(new FinishedModuleReplay.FinishedMethod(method.binding(), method.owner(),
          "b" + (method.infos().getFirst().index() + delta), method.descriptor(), method.docHash(),
          method.srcHash(), method.maxLocals(), infos, code));
    }
    return List.copyOf(shifted);
  }

  private static void require(boolean condition, String message) {
    if (!condition) throw new AssertionError(message);
  }
}
