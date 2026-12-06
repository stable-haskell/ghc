// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/** Closed lexical-context validation for the finished-method carrier. */
final class LexicalFinishedChecks {
  private static final String FIBER = "ghcjvm.rts.Fiber";
  private static final String WORD_CAPTURE = "([JI)[J";
  private static final String REF_CAPTURE = "([Ljava/lang/Object;I)[Ljava/lang/Object;";
  private static final String BYTE_ARRAY = "[Ljava/lang/Object;";
  private static final String ARRAY_THUNK_CTOR = "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V";
  private static final String STRICT_THUNK_CTOR = "(Lghcjvm/rts/Info;)V";
  private static final String OF_REF1_DESC = "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;";
  private static final String OF_WORD1_DESC = "(Lghcjvm/rts/Info;J)Lghcjvm/rts/Thunk;";
  private static final String OF_WORD1_REF1_DESC =
      "(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;";

  private LexicalFinishedChecks() {}

  /** Validates all lexical rows against the supplied physical method inventory and bodies. */
  static void verifyModule(List<FinishedModuleReplay.FinishedMethod> methods,
      List<LexicalInfoContext> contexts, List<BodyLiteralContext> literals,
      List<ConstructorLayoutContext> constructorLayouts) {
    verifyModule(methods, contexts, literals, constructorLayouts, List.of());
  }

  /**
   * Lexical verification with validated local-function labels reserved per owner. The
   * declared local FUNCTION rows are exact typed source rows carried from the module
   * join: they never resolve as public entries and their labels stay reserved in the
   * dense lexical placement. An empty local list behaves exactly like the
   * four-argument verification.
   */
  static void verifyModule(List<FinishedModuleReplay.FinishedMethod> methods,
      List<LexicalInfoContext> contexts, List<BodyLiteralContext> literals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<LocalFunctionInfoContext> localFunctions) {
    if (methods == null || contexts == null || literals == null || contexts.isEmpty()
        || localFunctions == null) {
      throw refused("lexical verification needs module methods and nonempty source contexts");
    }
    if (LexicalInfoContext.methodPositions(contexts, methods).size() != contexts.size()) {
      throw refused("lexical source rows do not uniquely join physical methods");
    }
    LexicalInfoContext.validatePlacement(contexts,
        LexicalInfoContext.publicEntryIndices(contexts, methods, localFunctions),
        localLabelsByOwner(localFunctions));
    Map<Integer, LexicalInfoContext> byLabel = new HashMap<>(contexts.size() * 2 + 1);
    for (LexicalInfoContext context : contexts) byLabel.put(context.label(), context);
    Map<Integer, FinishedModuleReplay.FinishedMethod> methodByLabel =
        new HashMap<>(methods.size() * 2 + 1);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      if (method.infos().size() != 1) throw refused("lexical method must declare one Info");
      FinishedModuleReplay.MethodInfo info = method.infos().get(0);
      if (methodByLabel.put(info.index(), method) != null) {
        throw refused("module lexical Info index is duplicated");
      }
    }
    Set<FinishedModuleReplay.Binding> contextualOwners = new HashSet<>(contexts.size() * 2 + 1);
    for (LexicalInfoContext context : contexts) contextualOwners.add(context.owner());
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      if (contextualOwners.contains(method.binding())) {
        checkExactFrameReservation(method, methods, contexts, localFunctions, constructorLayouts);
      }
    }
    for (LexicalInfoContext context : contexts) {
      FinishedModuleReplay.FinishedMethod method = methodByLabel.get(context.label());
      if (method == null || !method.binding().equals(context.owner())
          || !method.name().equals("b" + context.label())
          || method.infos().get(0).index() != context.infoIndex()) {
        throw refused("lexical source context does not match its physical method");
      }
      checkInfoGeometry(context, method.infos().get(0));
      if (context.role() instanceof LexicalInfoContext.Resume resume) {
        checkResumePopPrefix(method, resume);
      }
    }
    checkBodyLiteralReads(methods, literals);
    checkAllocationWindows(methods, contexts, byLabel, constructorLayouts);
  }

  /** True only for the two op forms admitted by the lexical carrier extension. */
  static boolean isContextualOp(FinishedModuleReplay.FinishedMethod method,
      FinishedModuleReplay.Op op) {
    if (op instanceof FinishedModuleReplay.FieldOp field) {
      return field.op().equals("getfield") && field.owner().equals(method.owner())
          && field.name().equals("bodyLiterals") && field.descriptor().equals(BYTE_ARRAY);
    }
    if (op instanceof FinishedModuleReplay.InvokeOp call) {
      return call.op().equals("invokestatic") && call.owner().equals("ghcjvm.rts.HeapClosureOps")
          && ((call.name().equals("captureWords") && call.descriptor().equals(WORD_CAPTURE))
              || (call.name().equals("captureRefs") && call.descriptor().equals(REF_CAPTURE)));
    }
    return false;
  }

  private static void checkInfoGeometry(LexicalInfoContext context,
      FinishedModuleReplay.MethodInfo info) {
    // Note [Single-pass bank counts]: the old gates streamed each slot
    // list once per bank query (up to six passes per thunk). One loop
    // below counts both banks together; the comparisons are unchanged.
    boolean valid;
    if (context.role() instanceof LexicalInfoContext.Thunk thunk) {
      int words = 0;
      int refs = 0;
      for (LexicalInfoContext.Slot slot : thunk.captures()) {
        if (slot.rep() == LexicalInfoContext.Rep.INT) words++;
        else refs++;
      }
      valid = info.kind() == FinishedModuleReplay.InfoKind.THUNK
          && info.formalArity() == thunk.factoryFormalArity()
          && info.incomingW() == words
          && info.incomingR() == refs
          && info.savedW() == words
          && info.savedR() == refs
          && info.captureWordsFullWidth() == (words != 0);
    } else if (context.role() instanceof LexicalInfoContext.Resume resume) {
      int words = 0;
      int refs = 0;
      for (LexicalInfoContext.Slot slot : resume.saved()) {
        if (slot.rep() == LexicalInfoContext.Rep.INT) words++;
        else refs++;
      }
      valid = info.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT
          && info.formalArity() == 1
          && info.incomingW() == 0 && info.incomingR() == 1
          && info.savedW() == words && info.savedR() == refs
          && !info.captureWordsFullWidth();
    } else {
      valid = false;
    }
    if (!valid) throw refused("physical Info geometry disagrees with lexical source context");
  }

  /** Pins the incoming REF drop and the source-declared mixed saved-bank pop order. */
  private static void checkResumePopPrefix(FinishedModuleReplay.FinishedMethod method,
      LexicalInfoContext.Resume resume) {
    List<FinishedModuleReplay.Op> code = method.code();
    if (code.size() < 13 || !(code.get(0) instanceof FinishedModuleReplay.LabelOp entry)
        || !entry.name().equals(method.name())
        || !code.get(1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !(code.get(2) instanceof FinishedModuleReplay.LdcIntOp reserveW)
        || reserveW.value() < 0 || reserveW.value() > 64
        || !(code.get(3) instanceof FinishedModuleReplay.LdcIntOp reserveR)
        || reserveR.value() < 0 || reserveR.value() > 64
        || !code.get(4).equals(new FinishedModuleReplay.InvokeOp("invokevirtual", FIBER,
            "reserveCurrentSegment", "(II)Z"))
        || !(code.get(5) instanceof FinishedModuleReplay.IfNeOp branch)
        || !code.get(6).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !code.get(7).equals(new FinishedModuleReplay.InvokeOp("invokevirtual", FIBER,
            "reserveFailed", "()I"))
        || !(code.get(8) instanceof FinishedModuleReplay.IReturnOp)
        || !(code.get(9) instanceof FinishedModuleReplay.LabelOp reserved)
        || !reserved.name().equals(branch.target())) {
      throw refused("resume lacks its one bounded stable-segment reservation prefix");
    }
    // See Note [Single-pass call census]: one pass counts both reserve
    // names; the two comparisons below are the old ones, unchanged.
    Map<String, Long> reserveCalls =
        countCalls(method, FIBER, "reserveCurrentSegment", "reserve");
    if (reserveCalls.get("reserveCurrentSegment") != 1
        || reserveCalls.get("reserve") != 0) {
      throw refused("resume lacks its one bounded stable-segment reservation prefix");
    }
    int at = 10;
    expect(method, at++, new FinishedModuleReplay.LoadOp("aload", 1));
    expect(method, at++, new FinishedModuleReplay.InvokeOp(
        "invokevirtual", FIBER, "popR", "()Ljava/lang/Object;"));
    expect(method, at++, new FinishedModuleReplay.PopOp());
    Set<Integer> localWords = new HashSet<>(resume.savedWords() * 2 + 1);
    Set<Integer> localRefs = new HashSet<>(resume.savedRefs() * 2 + 1);
    for (int i = 0; i < resume.savedRefs(); i++) {
      expect(method, at++, new FinishedModuleReplay.LoadOp("aload", 1));
      expect(method, at++, new FinishedModuleReplay.InvokeOp(
          "invokevirtual", FIBER, "popR", "()Ljava/lang/Object;"));
      if (at >= code.size() || !(code.get(at++) instanceof FinishedModuleReplay.StoreOp store)
          || !store.op().equals("astore") || store.slot() < 2
          || store.slot() >= method.maxLocals() || !localRefs.add(store.slot())) {
        throw refused("resume saved REF lane is not popped into one distinct typed local");
      }
    }
    for (int i = 0; i < resume.savedWords(); i++) {
      expect(method, at++, new FinishedModuleReplay.LoadOp("aload", 1));
      expect(method, at++, new FinishedModuleReplay.InvokeOp(
          "invokevirtual", FIBER, "popW", "()J"));
      if (at >= code.size() || !(code.get(at++) instanceof FinishedModuleReplay.StoreOp store)
          || !store.op().equals("lstore") || store.slot() < 2
          || store.slot() + 1 >= method.maxLocals() || !localWords.add(store.slot())) {
        throw refused("resume saved word lane is not popped into one distinct typed local");
      }
    }
    // Note [Single-pass copy scan]: the three overlap rules below
    // used to rescan the whole method per saved local (one pass per
    // word plus one per ref plus a final pass). The capture-copy store
    // slots are collected once in code order; each rule then scans
    // only that list. The visit order within each rule matches the old
    // nested scans exactly, so the first refusal of a multiply-invalid
    // method is unchanged.
    List<Integer> copySlots = new ArrayList<>();
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof FinishedModuleReplay.InvokeOp call)
          || !call.owner().equals("ghcjvm.rts.HeapClosureOps")
          || !(call.name().equals("captureWords") || call.name().equals("captureRefs"))
          || i + 1 >= code.size()
          || !(code.get(i + 1) instanceof FinishedModuleReplay.StoreOp store)
          || !store.op().equals("astore")) continue;
      copySlots.add(store.slot());
    }
    for (int word : localWords) {
      for (int other : localWords) {
        if (word != other && (word == other + 1 || other == word + 1)) {
          throw refused("resume saved word locals overlap their two-slot lanes");
        }
      }
      if (localRefs.contains(word) || localRefs.contains(word + 1)) {
        throw refused("resume saved word and REF locals overlap");
      }
      for (int slot : copySlots) {
        if (slot == word || slot == word + 1) {
          throw refused("copied array local overlaps a saved two-slot word");
        }
      }
    }
    for (int ref : localRefs) {
      for (int slot : copySlots) {
        if (slot == ref) {
          throw refused("copied array local aliases a saved REF local");
        }
      }
    }
    for (int slot : copySlots) {
      if (localRefs.contains(slot) || localWords.contains(slot)
          || localWords.contains(slot - 1)) {
        throw refused("copied bank local overlaps a saved resume local");
      }
    }
    // See Note [Single-pass call census].
    Map<String, Long> popCalls = countCalls(method, FIBER, "popR", "popW");
    if (popCalls.get("popR") != resume.savedRefs() + 1
        || popCalls.get("popW") != resume.savedWords()) {
      throw refused("resume physical pop counts disagree with source saved banks");
    }
  }

  /**
   * Exact source-owner frame budget. Public entry-body methods and unanchored lexical
   * resumes keep the single reservation branch with a straight allocation region. A
   * resume carrying a validated function_id whose exact logical entry resolves to the
   * same owner's declared private FUNCTION takes the two-way member-dispatch profile
   * instead, mirroring native {@code FinishedMethod.checkMemberResumeFlow}. An anchored
   * resume whose parent is a THUNK retains the straight rule.
   */
  private static void checkExactFrameReservation(FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.FinishedMethod> methods, List<LexicalInfoContext> contexts,
      List<LocalFunctionInfoContext> localFunctions,
      List<ConstructorLayoutContext> constructorLayouts) {
    List<FinishedModuleReplay.Op> code = method.code();
    if (method.infos().size() != 1) throw refused("contextual owner method needs one Info");
    FinishedModuleReplay.InfoKind kind = method.infos().get(0).kind();
    String reserveName = kind == FinishedModuleReplay.InfoKind.RETURN_POINT
        ? "reserveCurrentSegment" : "reserve";
    String otherReserve = reserveName.equals("reserve") ? "reserveCurrentSegment" : "reserve";
    if (code.size() < 11 || !(code.get(0) instanceof FinishedModuleReplay.LabelOp entry)
        || !entry.name().equals(method.name())
        || !code.get(1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !(code.get(2) instanceof FinishedModuleReplay.LdcIntOp reserveW)
        || !(code.get(3) instanceof FinishedModuleReplay.LdcIntOp reserveR)
        || reserveW.value() < 0 || reserveW.value() > 64
        || reserveR.value() < 0 || reserveR.value() > 64
        || !code.get(4).equals(new FinishedModuleReplay.InvokeOp(
            "invokevirtual", FIBER, reserveName, "(II)Z"))
        || !(code.get(5) instanceof FinishedModuleReplay.IfNeOp branch)
        || !code.get(6).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !code.get(7).equals(new FinishedModuleReplay.InvokeOp(
            "invokevirtual", FIBER, "reserveFailed", "()I"))
        || !(code.get(8) instanceof FinishedModuleReplay.IReturnOp)
        || !(code.get(9) instanceof FinishedModuleReplay.LabelOp ready)
        || !ready.name().equals(branch.target())) {
      throw refused("contextual owner lacks its one role-correct reservation failure prefix");
    }
    // See Note [Single-pass call census]: the reservation, push, and
    // failure counts below used to cost six full passes; one pass
    // counts all six names, and every comparison is unchanged.
    Map<String, Long> frameCalls = countCalls(method, FIBER, reserveName, otherReserve,
        "reserveFailed", "pushW", "pushR", "pushInfo");
    if (frameCalls.get(reserveName) != 1
        || frameCalls.get(otherReserve) != 0
        || frameCalls.get("reserveFailed") != 1) {
      throw refused("contextual owner lacks its one role-correct reservation failure prefix");
    }
    long pushW = frameCalls.get("pushW");
    long pushR = frameCalls.get("pushR");
    long pushInfo = frameCalls.get("pushInfo");
    if (pushW > 64 || pushR + pushInfo > 64
        || reserveW.value() != pushW || reserveR.value() != pushR + pushInfo) {
      throw refused("contextual owner reserve operands do not equal its complete push budget");
    }
    ResumeDispatch dispatch =
        dispatchProfile(method, methods, contexts, localFunctions, constructorLayouts);
    if (dispatch != null) {
      checkResumeDispatch(method, dispatch, constructorLayouts);
      return;
    }
    // See Note [Single-pass op census]: one pass below replaces the
    // five stream passes this rule used to run; every comparison is
    // unchanged.
    OpCensus census = census(code);
    if (census.labels() != 2 || census.ifNe() != 1
        || census.gotoCount() + census.ifEq() + census.ifLt() != 0
        || census.ireturns() != 2 || census.otherReturns() != 0
        || !(code.get(code.size() - 1) instanceof FinishedModuleReplay.IReturnOp)) {
      throw refused("contextual owner frame budget contains an internal branch or return");
    }
    for (int i = 10; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && !allowedContextualInvoke(call, i, code.size(), constructorLayouts)) {
        throw refused("contextual owner invokes an operation outside its bounded frame window: "
            + call.op() + " " + call.owner() + "." + call.name() + call.descriptor());
      }
    }
  }

  /**
   * Tag-dispatch resume profile, or null when the straight-line frame rule applies. A
   * source-anchored dispatch needs a lexical resume carrying a function_id whose exact
   * logical entry resolves to the same owner's declared private FUNCTION row: not
   * merely any FUNCTION method, and not an anchored THUNK. An unanchored resume takes
   * the entry-body profile, but only when its logical entry is not a declared private
   * FUNCTION method: a forged unanchored resume claiming a member function entry keeps
   * the straight rule. The tail start follows the validated mixed saved-bank pop
   * geometry in both profiles.
   */
  private record ResumeDispatch(LexicalInfoContext.Resume resume, int tailStart) {}

  private static ResumeDispatch dispatchProfile(FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.FinishedMethod> methods, List<LexicalInfoContext> contexts,
      List<LocalFunctionInfoContext> localFunctions,
      List<ConstructorLayoutContext> constructorLayouts) {
    if (method.infos().size() != 1
        || method.infos().get(0).kind() != FinishedModuleReplay.InfoKind.RETURN_POINT) {
      return null;
    }
    LexicalInfoContext found = null;
    for (LexicalInfoContext context : contexts) {
      if (context.owner().equals(method.binding())
          && context.label() == method.infos().get(0).index()
          && context.role() instanceof LexicalInfoContext.Resume) {
        if (found != null) return null;
        found = context;
      }
    }
    if (found == null) return null;
    if (!(found.role() instanceof LexicalInfoContext.Resume resume)) return null;
    int tailStart = 10 + 3 + 3 * resume.savedRefs() + 3 * resume.savedWords();
    if (tailStart < 13 || tailStart >= method.code().size()) return null;
    if (found.functionId() != null) {
      LocalFunctionInfoContext parent = null;
      for (LocalFunctionInfoContext local : localFunctions) {
        if (local.owner().equals(method.binding())
            && local.id().equals(found.functionId())
            && local.label() == resume.entryLabel()) {
          if (parent != null) return null;
          parent = local;
        }
      }
      if (parent == null || parent.label() >= found.label()) return null;
      return new ResumeDispatch(resume, tailStart);
    }
    for (FinishedModuleReplay.FinishedMethod entry : methods) {
      if (entry.binding().equals(method.binding())
          && !entry.infos().isEmpty()
          && entry.infos().get(0).index() == resume.entryLabel()
          && entry.infos().get(0).kind()
              == FinishedModuleReplay.InfoKind.FUNCTION) {
        return null;
      }
    }
    List<FinishedModuleReplay.Op> tail = method.code().subList(tailStart, method.code().size());
    Set<Integer> tags = new HashSet<>(
        constructorLayouts == null ? 4 : constructorLayouts.size() * 2 + 1);
    if (constructorLayouts != null) {
      for (ConstructorLayoutContext layout : constructorLayouts) tags.add(layout.tag());
    }
    if (findDispatchWindow(tail, tags) == null) return null;
    return new ResumeDispatch(resume, tailStart);
  }

  /**
   * Tag dispatch over the delivered constructor for a member-anchored or entry-body
   * resume, mirroring native {@code FinishedMethod.checkMemberResumeFlow}: the exact
   * source tag load on {@code Fiber.r[0]} ({@code Con.info.tag}) once, one conditional
   * per data arm in source order over distinct source arm labels, an optional single
   * goto to the untargeted fallthrough (the final data arm, or the trailing DEFAULT),
   * straight segments with a valid terminal Haskell status per arm, one return per arm
   * plus the reserve-fail path, and no loops, arbitrary labels, extra conditionals, or
   * semantic calls outside the bounded window. The two-way member dispatch is the
   * exact two-arm instance of this rule.
   */
  private static void checkResumeDispatch(FinishedModuleReplay.FinishedMethod method,
      ResumeDispatch dispatch, List<ConstructorLayoutContext> constructorLayouts) {
    List<FinishedModuleReplay.Op> code = method.code();
    List<FinishedModuleReplay.Op> tail = code.subList(dispatch.tailStart(), code.size());
    Set<Integer> tags = new HashSet<>(
        constructorLayouts == null ? 4 : constructorLayouts.size() * 2 + 1);
    if (constructorLayouts != null) {
      for (ConstructorLayoutContext layout : constructorLayouts) tags.add(layout.tag());
    }
    DispatchWindow window = findDispatchWindow(tail, tags);
    if (window == null) {
      throw refused("member dispatch shape");
    }
    int arms = window.armLabels().size();
    int compares = window.tags().size();
    int gotos = window.gotoTarget() == null ? 0 : 1;
    // See Note [Single-pass op census]: one pass below replaces the
    // seven stream passes this rule used to run; every comparison is
    // unchanged.
    OpCensus census = census(code);
    long labels = census.labels();
    long ifNe = census.ifNe();
    long ifEq = census.ifEq();
    long gotoCount = census.gotoCount();
    long ifLt = census.ifLt();
    long returns = census.ireturns();
    long otherReturns = census.otherReturns();
    Set<String> labelNames = new HashSet<>(code.size() / 4 + 1);
    for (FinishedModuleReplay.Op op : code) {
      if (op instanceof FinishedModuleReplay.LabelOp label) labelNames.add(label.name());
    }
    if (labels != 2 + arms || labelNames.size() != labels || ifNe != 1 || ifEq != compares
        || gotoCount != gotos || ifLt != 0 || returns != 1 + arms || otherReturns != 0
        || !(code.get(code.size() - 1) instanceof FinishedModuleReplay.IReturnOp)) {
      throw refused("resume dispatch needs one reservation branch plus one tag branch per data arm");
    }
    for (List<FinishedModuleReplay.Op> arm : window.arms()) {
      if (arm.isEmpty() || !(arm.get(arm.size() - 1) instanceof FinishedModuleReplay.IReturnOp)) {
        throw refused("resume dispatch arm lacks a terminal Haskell status");
      }
      for (FinishedModuleReplay.Op op : arm) {
        if (op instanceof FinishedModuleReplay.LabelOp || op instanceof FinishedModuleReplay.GotoOp
            || op instanceof FinishedModuleReplay.IfNeOp || op instanceof FinishedModuleReplay.IfEqOp
            || op instanceof FinishedModuleReplay.IfLtOp
            || op instanceof FinishedModuleReplay.AReturnOp) {
          throw refused("resume dispatch arm is not straight");
        }
      }
    }
    for (int i = 10; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && !allowedResumeDispatchInvoke(call, i, code, constructorLayouts)) {
        throw refused("resume dispatch invokes an operation outside its bounded window: "
            + call.op() + " " + call.owner() + "." + call.name() + call.descriptor());
      }
    }
  }

  /**
   * One parsed tag dispatch: the compared source tags alongside their arm labels in
   * source order, the optional goto to the untargeted fallthrough (absent when the
   * trailing DEFAULT falls through), and the arm labels with their straight segments
   * in source order. The last arm is the untargeted fallthrough.
   */
  private record DispatchWindow(List<Long> tags, List<String> compareArms, String gotoTarget,
      List<String> armLabels, List<List<FinishedModuleReplay.Op>> arms) {}

  /**
   * Locates the single exact tag-dispatch window in the post-pop tail: the source tag
   * load on {@code Fiber.r[0]} through {@code Con.info.tag} with the tag in a shared
   * int slot, one compare per data arm against a known constructor tag in source
   * order, an optional single goto to the untargeted fallthrough, then the arm labels
   * with straight segments in source order. No label may precede the window, at most
   * one tag load may appear in the whole tail, and no arm may carry a further label.
   */
  private static DispatchWindow findDispatchWindow(List<FinishedModuleReplay.Op> tail,
      Set<Integer> tags) {
    int starts = 0;
    int at = -1;
    for (int i = 0; i + 8 <= tail.size(); i++) {
      if (isTagLoad(tail, i)) {
        starts++;
        at = i;
      }
    }
    if (starts != 1) return null;
    for (int i = 0; i < at; i++) {
      if (tail.get(i) instanceof FinishedModuleReplay.LabelOp) return null;
    }
    if (!(tail.get(at + 7) instanceof FinishedModuleReplay.StoreOp store)
        || !store.op().equals("istore")) {
      return null;
    }
    int slot = store.slot();
    int p = at + 8;
    List<Long> compared = new ArrayList<>(4);
    List<String> compareArms = new ArrayList<>(4);
    while (p + 5 <= tail.size()
        && tail.get(p) instanceof FinishedModuleReplay.LoadOp reload
        && reload.op().equals("iload") && reload.slot() == slot
        && tail.get(p + 1) instanceof FinishedModuleReplay.I2LOp
        && tail.get(p + 2) instanceof FinishedModuleReplay.LdcLongOp tagValue
        && tagValue.value() >= 0 && tagValue.value() <= Integer.MAX_VALUE
        && tags.contains((int) tagValue.value())
        && tail.get(p + 3) instanceof FinishedModuleReplay.LCmpOp
        && tail.get(p + 4) instanceof FinishedModuleReplay.IfEqOp ifEq) {
      compared.add(tagValue.value());
      compareArms.add(ifEq.target());
      p += 5;
    }
    if (compared.isEmpty()) return null;
    String gotoTarget = null;
    if (p < tail.size() && tail.get(p) instanceof FinishedModuleReplay.GotoOp go) {
      gotoTarget = go.target();
      p += 1;
    }
    List<String> armLabels = new ArrayList<>(4);
    List<List<FinishedModuleReplay.Op>> armList = new ArrayList<>(4);
    while (p < tail.size()) {
      if (!(tail.get(p) instanceof FinishedModuleReplay.LabelOp arm)) return null;
      int q = p + 1;
      while (q < tail.size() && !(tail.get(q) instanceof FinishedModuleReplay.LabelOp)) q++;
      armLabels.add(arm.name());
      armList.add(List.copyOf(tail.subList(p + 1, q)));
      p = q;
    }
    if (armLabels.isEmpty() || compareArms.size() + 1 != armLabels.size()) return null;
    for (int i = 0; i < compareArms.size(); i++) {
      if (!compareArms.get(i).equals(armLabels.get(i))) return null;
    }
    // Note [Single-pass duplicate scan]: the old tail ran a linear
    // `contains` scan plus two set-copy duplicate checks. One pass per
    // list below answers all three; every shape still resolves to the
    // same window-or-null outcome.
    Set<Long> seenTags = new HashSet<>(compared.size() * 2 + 1);
    for (Long tag : compared) {
      if (!seenTags.add(tag)) return null;
    }
    Set<String> seenCompareArms = new HashSet<>(compareArms.size() * 2 + 1);
    seenCompareArms.addAll(compareArms);
    Set<String> seenArms = new HashSet<>(armLabels.size() * 2 + 1);
    for (String arm : armLabels) {
      if (!seenArms.add(arm)) return null;
    }
    if (seenCompareArms.contains(armLabels.get(armLabels.size() - 1))) return null;
    if (gotoTarget != null && !gotoTarget.equals(armLabels.get(armLabels.size() - 1))) {
      return null;
    }
    return new DispatchWindow(
        List.copyOf(compared), List.copyOf(compareArms), gotoTarget,
        List.copyOf(armLabels), List.copyOf(armList));
  }

  /** Exact source tag load: {@code Fiber.r[0]} to {@code Con} to {@code info.tag}. */
  private static boolean isTagLoad(List<FinishedModuleReplay.Op> tail, int at) {
    if (!tail.get(at).equals(new FinishedModuleReplay.LoadOp("aload", 1))) return false;
    if (!(tail.get(at + 1) instanceof FinishedModuleReplay.FieldOp bank)
        || !bank.op().equals("getfield") || !bank.owner().equals(FIBER)
        || !bank.name().equals("r") || !bank.descriptor().equals(BYTE_ARRAY)) return false;
    if (!(tail.get(at + 2) instanceof FinishedModuleReplay.LdcIntOp zero)
        || zero.value() != 0) return false;
    if (!(tail.get(at + 3) instanceof FinishedModuleReplay.ArrayOp load)
        || !load.op().equals("aaload")) return false;
    if (!(tail.get(at + 4) instanceof FinishedModuleReplay.CheckCastOp cast)
        || !cast.cls().equals("ghcjvm.rts.Con")) return false;
    if (!(tail.get(at + 5) instanceof FinishedModuleReplay.FieldOp info)
        || !info.op().equals("getfield") || !info.owner().equals("ghcjvm.rts.Con")
        || !info.name().equals("info") || !info.descriptor().equals("Lghcjvm/rts/Info;")) {
      return false;
    }
    if (!(tail.get(at + 6) instanceof FinishedModuleReplay.FieldOp tag)
        || !tag.op().equals("getfield") || !tag.owner().equals("ghcjvm.rts.Info")
        || !tag.name().equals("tag") || !tag.descriptor().equals("I")) {
      return false;
    }
    return tail.get(at + 7) instanceof FinishedModuleReplay.StoreOp store
        && store.op().equals("istore");
  }

  /**
   * Bounded call allowlist for tag-dispatch resumes. Every non-Apply call keeps the
   * exact contextual frame window; an Apply tail transfer is admitted only immediately
   * before its arm's terminal Haskell status, mirroring the native dispatch gate.
   */
  private static boolean allowedResumeDispatchInvoke(FinishedModuleReplay.InvokeOp call,
      int index, List<FinishedModuleReplay.Op> code,
      List<ConstructorLayoutContext> constructorLayouts) {
    if (call.owner().equals("ghcjvm.rts.Apply") && call.op().equals("invokestatic")) {
      boolean apply = switch (call.name()) {
        case "applyRef" -> call.descriptor().equals(
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I");
        case "applyWord" -> call.descriptor().equals(
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I");
        case "applyVoid" -> call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I");
        default -> false;
      };
      return apply && index + 1 < code.size()
          && code.get(index + 1) instanceof FinishedModuleReplay.IReturnOp;
    }
    return allowedContextualInvoke(call, index, code.size(), constructorLayouts);
  }

  private static boolean allowedContextualInvoke(FinishedModuleReplay.InvokeOp call,
      int index, int size, List<ConstructorLayoutContext> constructorLayouts) {
    if (call.owner().equals(FIBER) && call.op().equals("invokevirtual")) {
      return switch (call.name()) {
        case "reserve", "reserveCurrentSegment" -> call.descriptor().equals("(II)Z");
        case "reserveFailed" -> call.descriptor().equals("()I");
        case "pushInfo" -> call.descriptor().equals("(Lghcjvm/rts/Info;)V");
        case "pushW" -> call.descriptor().equals("(J)V");
        case "pushR" -> call.descriptor().equals("(Ljava/lang/Object;)V");
        case "popW" -> call.descriptor().equals("()J");
        case "popR" -> call.descriptor().equals("()Ljava/lang/Object;");
        case "takeR" -> call.descriptor().equals("(I)Ljava/lang/Object;");
        default -> false;
      };
    }
    if (call.owner().equals("ghcjvm.rts.HeapClosureOps") && call.op().equals("invokestatic")) {
      return (call.name().equals("captureWords") && call.descriptor().equals(WORD_CAPTURE))
          || (call.name().equals("captureRefs") && call.descriptor().equals(REF_CAPTURE))
          || (call.name().equals("constructorSizeWords")
              && call.descriptor().equals("(Lghcjvm/rts/Info;)I"));
    }
    if (call.owner().equals("ghcjvm.rts.AllocationCharge") && call.op().equals("invokestatic")) {
      return call.name().equals("chargeAfterSuccess")
          && call.descriptor().equals("(Lghcjvm/rts/Fiber;J)V");
    }
    if (call.owner().equals("ghcjvm.rts.ApplyFrame") && call.op().equals("invokestatic")) {
      return switch (call.name()) {
        case "ref" -> call.descriptor().equals("()Lghcjvm/rts/Info;");
        case "word" -> call.descriptor().equals("()Lghcjvm/rts/Info;");
        case "voidFrame" -> call.descriptor().equals("()Lghcjvm/rts/Info;");
        default -> false;
      };
    }
    if (call.owner().equals("ghcjvm.rts.Apply") && call.op().equals("invokestatic")) {
      return index == size - 2 && switch (call.name()) {
        case "applyRef" -> call.descriptor().equals(
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I");
        case "applyWord" -> call.descriptor().equals(
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I");
        case "applyVoid" -> call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I");
        default -> false;
      };
    }
    if (call.owner().equals("ghcjvm.rts.Thunk") && call.op().equals("invokestatic")) {
      return (call.name().equals("ofRef1") && call.descriptor().equals(OF_REF1_DESC))
          || (call.name().equals("ofWord1") && call.descriptor().equals(OF_WORD1_DESC))
          || (call.name().equals("ofWord1Ref1")
              && call.descriptor().equals(OF_WORD1_REF1_DESC));
    }
    return allowedConstructor(call, constructorLayouts);
  }

  private static void expect(FinishedModuleReplay.FinishedMethod method, int index,
      FinishedModuleReplay.Op expected) {
    if (index >= method.code().size() || !method.code().get(index).equals(expected)) {
      throw refused("resume saved-bank pop order disagrees with its source lane geometry");
    }
  }

  /**
   * One-pass branch/return census shared by the straight-line and
   * dispatch frame rules.
   */
  private record OpCensus(long labels, long ifNe, long ifEq, long gotoCount,
      long ifLt, long ireturns, long otherReturns) {}

  /**
   * Note [Single-pass op census]: the frame rules used to stream the
   * method code once per counted op kind (five and seven passes). One
   * loop below counts every kind together; each rule reads the kinds
   * it needs, and every comparison is unchanged.
   */
  private static OpCensus census(List<FinishedModuleReplay.Op> code) {
    long labels = 0;
    long ifNe = 0;
    long ifEq = 0;
    long gotoCount = 0;
    long ifLt = 0;
    long ireturns = 0;
    long otherReturns = 0;
    for (FinishedModuleReplay.Op op : code) {
      if (op instanceof FinishedModuleReplay.LabelOp) labels++;
      else if (op instanceof FinishedModuleReplay.IfNeOp) ifNe++;
      else if (op instanceof FinishedModuleReplay.IfEqOp) ifEq++;
      else if (op instanceof FinishedModuleReplay.GotoOp) gotoCount++;
      else if (op instanceof FinishedModuleReplay.IfLtOp) ifLt++;
      else if (op instanceof FinishedModuleReplay.IReturnOp) ireturns++;
      else if (op instanceof FinishedModuleReplay.AReturnOp
          || op instanceof FinishedModuleReplay.ReturnOp) otherReturns++;
    }
    return new OpCensus(labels, ifNe, ifEq, gotoCount, ifLt, ireturns, otherReturns);
  }

  /**
   * Note [Single-pass call census]: every frame rule used to run one
   * full code pass per counted call (up to five passes per method).
   * One pass below counts every requested name together; callers read
   * the names they need, and every comparison is unchanged.
   */
  private static Map<String, Long> countCalls(FinishedModuleReplay.FinishedMethod method,
      String owner, String... names) {
    Map<String, Long> counts = new LinkedHashMap<>(names.length * 2 + 1);
    for (String name : names) counts.put(name, 0L);
    for (FinishedModuleReplay.Op op : method.code()) {
      if (op instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals(owner)) {
        Long seen = counts.get(call.name());
        if (seen != null) counts.put(call.name(), seen + 1);
      }
    }
    return counts;
  }

  private static void checkBodyLiteralReads(List<FinishedModuleReplay.FinishedMethod> methods,
      List<BodyLiteralContext> literals) {
    Map<ReadKey, Integer> expected = new HashMap<>(literals.size() * 2 + 1);
    for (BodyLiteralContext literal : literals) {
      for (BodyLiteralContext.Use use : literal.uses()) {
        expected.merge(new ReadKey(use.owner(), use.entryLabel(), literal.index()), 1, Integer::sum);
      }
    }
    Map<ReadKey, Integer> actual = new HashMap<>(literals.size() * 2 + 1);
    int fields = 0;
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      List<FinishedModuleReplay.Op> code = method.code();
      for (int i = 0; i < code.size(); i++) {
        if (!(code.get(i) instanceof FinishedModuleReplay.FieldOp field)
            || !field.name().equals("bodyLiterals")) continue;
        fields++;
        if (!field.op().equals("getfield") || !field.owner().equals(method.owner())
            || !field.descriptor().equals(BYTE_ARRAY) || i < 1 || i + 3 >= code.size()
            || !code.get(i - 1).equals(new FinishedModuleReplay.LoadOp("aload", 0))
            || !(code.get(i + 1) instanceof FinishedModuleReplay.LdcIntOp index)
            || !code.get(i + 2).equals(new FinishedModuleReplay.ArrayOp("aaload"))
            || !(code.get(i + 3) instanceof FinishedModuleReplay.StoreOp store)
            || !store.op().equals("astore") || store.slot() < 2
            || store.slot() >= method.maxLocals()) {
          throw refused("body literal read is not the exact module-pool load window");
        }
        actual.merge(new ReadKey(method.binding(), method.infos().get(0).index(), index.value()),
            1, Integer::sum);
      }
    }
    int uses = expected.values().stream().mapToInt(Integer::intValue).sum();
    if (fields != uses || !actual.equals(expected)) {
      throw refused("physical body literal reads disagree with source literal use ownership");
    }
  }

  private static void checkAllocationWindows(List<FinishedModuleReplay.FinishedMethod> methods,
      List<LexicalInfoContext> contexts, Map<Integer, LexicalInfoContext> contextByLabel,
      List<ConstructorLayoutContext> constructorLayouts) {
    int methodCount = methods.size();
    Map<CopyKey, CopyResult> copies = new LinkedHashMap<>(methodCount * 2 + 1);
    Set<CopyKey> consumedCopies = new HashSet<>(methodCount * 2 + 1);
    Map<CopyKey, Integer> copyConsumedAt = new HashMap<>(methodCount * 2 + 1);
    Set<OpPosition> copiedArrayLoads = new HashSet<>(methodCount * 2 + 1);
    Set<OpPosition> constructedArrayClosures = new HashSet<>(methodCount * 2 + 1);
    Set<OpPosition> strictThunkInits = new HashSet<>(methodCount * 2 + 1);
    Set<OpPosition> strictThunkNews = new HashSet<>(methodCount * 2 + 1);
    Set<StagePos> factoryStages = new HashSet<>(methodCount * 2 + 1);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      List<FinishedModuleReplay.Op> code = method.code();
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
            && call.owner().equals("ghcjvm.rts.HeapClosureOps")
            && (call.name().equals("captureWords") || call.name().equals("captureRefs"))) {
          if (!(isWordCapture(call) || isRefCapture(call)) || i < 3 || i + 1 >= code.size()
              || !code.get(i - 3).equals(new FinishedModuleReplay.LoadOp("aload", 1))
              || !(code.get(i - 2) instanceof FinishedModuleReplay.FieldOp field)
              || !field.op().equals("getfield") || !field.owner().equals(FIBER)
              || !field.name().equals(isWordCapture(call) ? "w" : "r")
              || !field.descriptor().equals(isWordCapture(call) ? "[J" : BYTE_ARRAY)
              || !(code.get(i - 1) instanceof FinishedModuleReplay.LdcIntOp prefix)
              || prefix.value() < 0 || prefix.value() > 64
              || !(code.get(i + 1) instanceof FinishedModuleReplay.StoreOp store)
              || !store.op().equals("astore") || store.slot() < 2
              || store.slot() >= method.maxLocals()) {
            throw refused("capture helper must copy a bounded current Fiber bank prefix");
          }
          copies.put(new CopyKey(method, i),
              new CopyResult(method, prefix.value(), store.slot()));
        }
      }
    }
    Set<Integer> thunkTargets = new HashSet<>(methods.size() * 2 + 1);
    Map<Integer, FinishedModuleReplay.FinishedMethod> methodByLabel =
        new HashMap<>(methods.size() * 2 + 1);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      if (method.infos().size() == 1) {
        methodByLabel.putIfAbsent(method.infos().get(0).index(), method);
      }
    }
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      List<FinishedModuleReplay.Op> code = method.code();
      for (int i = 0; i < code.size(); i++) {
        if (!(code.get(i) instanceof FinishedModuleReplay.InvokeOp call)
            || !call.op().equals("invokespecial") || !call.name().equals("<init>")) continue;
        if (!allowedConstructor(call, constructorLayouts)) {
          throw refused("lexical module uses an unadmitted constructor call");
        }
        boolean thunk = call.owner().equals("ghcjvm.rts.Thunk");
        boolean conN = call.owner().equals("ghcjvm.rts.Con$ConN");
        if (!thunk && !conN) continue;
        if (thunk && call.descriptor().equals(STRICT_THUNK_CTOR)) {
          checkStrictThunkWindow(method, code, i, contextByLabel, methodByLabel,
              strictThunkInits, strictThunkNews, thunkTargets);
          continue;
        }
        String descriptor = "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V";
        if (!call.descriptor().equals(descriptor) || i < 15 || i + 1 >= code.size()
            || !(code.get(i - 15) instanceof FinishedModuleReplay.InvokeOp wordCopy)
            || !isWordCapture(wordCopy) || !(code.get(i - 10) instanceof FinishedModuleReplay.InvokeOp refCopy)
            || !isRefCapture(refCopy)
            || !(code.get(i - 8) instanceof FinishedModuleReplay.NewOp fresh)
            || !fresh.cls().equals(call.owner())
            || !code.get(i - 7).equals(new FinishedModuleReplay.DupOp())
            || !code.get(i - 6).equals(new FinishedModuleReplay.LoadOp("aload", 0))
            || !(code.get(i - 5) instanceof FinishedModuleReplay.FieldOp table)
            || !table.op().equals("getfield") || !table.owner().equals(method.owner())
            || !table.name().equals(thunk ? "infos" : "cons")
            || !table.descriptor().equals("[Lghcjvm/rts/Info;")
            || !(code.get(i - 4) instanceof FinishedModuleReplay.LdcIntOp target)
            || !code.get(i - 3).equals(new FinishedModuleReplay.ArrayOp("aaload"))
            || !(code.get(i - 2) instanceof FinishedModuleReplay.LoadOp wordLoad)
            || !wordLoad.op().equals("aload")
            || !(code.get(i - 1) instanceof FinishedModuleReplay.LoadOp refLoad)
            || !refLoad.op().equals("aload")
            || !(code.get(i + 1) instanceof FinishedModuleReplay.StoreOp stored)
            || !stored.op().equals("astore") || stored.slot() < 2
            || stored.slot() >= method.maxLocals()) {
          throw refused("captured closure allocation is not the exact typed array constructor window");
        }
        if (!constructedArrayClosures.add(new OpPosition(method, i - 8))) {
          throw refused("captured closure allocation window is duplicated");
        }
        CopyKey wordIndex = new CopyKey(method, i - 15);
        CopyKey refIndex = new CopyKey(method, i - 10);
        CopyResult word = copies.get(wordIndex);
        CopyResult refs = copies.get(refIndex);
        if (word == null || refs == null || word.method() != method || refs.method() != method
            || word.local() != wordLoad.slot() || refs.local() != refLoad.slot()
            || word.local() == refs.local() || stored.slot() == word.local()
            || stored.slot() == refs.local()
            || !consumedCopies.add(wordIndex) || !consumedCopies.add(refIndex)) {
          throw refused("captured closure arrays are not freshly copied and consumed once");
        }
        copyConsumedAt.put(wordIndex, i);
        copyConsumedAt.put(refIndex, i);
        copiedArrayLoads.add(new OpPosition(method, i - 2));
        copiedArrayLoads.add(new OpPosition(method, i - 1));
        if (thunk) {
          LexicalInfoContext context = contextByLabel.get(target.value());
          if (context == null || !context.owner().equals(method.binding())
              || !(context.role() instanceof LexicalInfoContext.Thunk shape)
              || word.prefix() != shape.captureWords() || refs.prefix() != shape.captureRefs()) {
            throw refused("local Thunk constructor target or capture prefixes disagree with source");
          }
          thunkTargets.add(target.value());
        } else {
          if (target.value() < 0 || target.value() >= constructorLayouts.size()) {
          throw refused("Con$ConN target index is outside the source constructor table");
          }
          ConstructorLayoutContext layout = constructorLayouts.get(target.value());
          layout.requireArrayRepresentable();
          // See ConstructorLayoutContext.bankCounts: one pass answers
          // both bank queries below.
          int[] banks = layout.bankCounts();
          if (word.prefix() != banks[0]
              || refs.prefix() != banks[1]) {
          throw refused("Con$ConN captured bank prefixes disagree with its source field layout");
          }
        }
      }
    }
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      List<FinishedModuleReplay.Op> code = method.code();
      for (int i = 0; i < code.size(); i++) {
        if (!(code.get(i) instanceof FinishedModuleReplay.InvokeOp call)
            || !call.op().equals("invokestatic")
            || !call.owner().equals("ghcjvm.rts.Thunk")) {
          continue;
        }
        if (call.name().equals("ofRef1") && call.descriptor().equals(OF_REF1_DESC)) {
          checkOfRef1Window(method, code, i, contextByLabel, methodByLabel, factoryStages,
              thunkTargets, copies, copyConsumedAt);
        } else if (call.name().equals("ofWord1") && call.descriptor().equals(OF_WORD1_DESC)) {
          checkOfWord1Window(method, code, i, contextByLabel, methodByLabel, thunkTargets);
        } else if (call.name().equals("ofWord1Ref1")
            && call.descriptor().equals(OF_WORD1_REF1_DESC)) {
          checkOfWord1Ref1Window(method, code, i, contextByLabel, methodByLabel, factoryStages,
              thunkTargets, copies, copyConsumedAt);
        } else if (call.name().equals("touch")) {
          continue;
        } else {
          throw refused("lexical module uses an unadmitted Thunk factory call");
        }
      }
    }
    for (CopyKey index : copies.keySet()) {
      if (!consumedCopies.contains(index)) {
        throw refused("captured Fiber bank prefix escapes its one approved closure constructor");
      }
    }
    // Per-method Integer/Long projections of the method-keyed position sets
    // below. The per-op escape loop must not rehash whole methods (record
    // hashCode walks the full op stream); identity keys are safe here
    // because every method reference below comes from the same parsed
    // `methods` list instance. Same membership, cheaper key: verdicts are
    // unchanged.
    Map<FinishedModuleReplay.FinishedMethod, Set<Integer>> copySlotsByMethod =
        new IdentityHashMap<>();
    for (CopyResult result : copies.values()) {
      copySlotsByMethod.computeIfAbsent(result.method(), ignored -> new HashSet<>(4))
          .add(result.local());
    }
    Map<FinishedModuleReplay.FinishedMethod, Set<Integer>> copyLoadsByMethod =
        new IdentityHashMap<>();
    for (OpPosition load : copiedArrayLoads) {
      copyLoadsByMethod.computeIfAbsent(load.method(), ignored -> new HashSet<>(4))
          .add(load.index());
    }
    Map<FinishedModuleReplay.FinishedMethod, Set<Long>> stagesByMethod =
        new IdentityHashMap<>();
    for (StagePos stage : factoryStages) {
      stagesByMethod.computeIfAbsent(stage.method(), ignored -> new HashSet<>(4))
          .add(stageKey(stage.slot(), stage.index()));
    }
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      List<FinishedModuleReplay.Op> code = method.code();
      for (int i = 0; i < code.size(); i++) {
        FinishedModuleReplay.Op op = code.get(i);
        if (op instanceof FinishedModuleReplay.LoadOp load && load.op().equals("aload")
            && copySlotsByMethod.getOrDefault(method, Set.of()).contains(load.slot())
            && !copyLoadsByMethod.getOrDefault(method, Set.of()).contains(i)
            && !stagesByMethod.getOrDefault(method, Set.of()).contains(stageKey(load.slot(), i))) {
          throw refused("captured Fiber bank array is read outside its one closure constructor");
        }
        if (op instanceof FinishedModuleReplay.StoreOp store && store.op().equals("astore")
            && copySlotsByMethod.getOrDefault(method, Set.of()).contains(store.slot())) {
          boolean copyResult = i > 0 && code.get(i - 1) instanceof FinishedModuleReplay.InvokeOp call
              && call.owner().equals("ghcjvm.rts.HeapClosureOps")
                  && (call.name().equals("captureWords") || call.name().equals("captureRefs"));
          boolean factoryStage = stagesByMethod.getOrDefault(method, Set.of())
              .contains(stageKey(store.slot(), i));
          if (!copyResult && !factoryStage) {
            throw refused("captured Fiber bank local is overwritten outside its capture helper");
          }
        }
        if (op instanceof FinishedModuleReplay.NewOp fresh
            && !admittedAllocationClasses(constructorLayouts).contains(fresh.cls())) {
          throw refused("lexical module allocates an unadmitted RTS class");
        }
        if (op instanceof FinishedModuleReplay.NewOp fresh
            && !fresh.cls().equals("ghcjvm.rts.Thunk")
            && !fresh.cls().equals("ghcjvm.rts.Con$ConN")
            && admittedAllocationClasses(constructorLayouts).contains(fresh.cls())) {
          checkDirectAllocationWindow(method, code, i, fresh.cls(), constructorLayouts);
        }
        if (op instanceof FinishedModuleReplay.NewOp fresh
            && (fresh.cls().equals("ghcjvm.rts.Thunk") || fresh.cls().equals("ghcjvm.rts.Con$ConN"))
            && !constructedArrayClosures.contains(new OpPosition(method, i))
            && !strictThunkNews.contains(new OpPosition(method, i))) {
          throw refused("captured closure allocation has no matching typed constructor call");
        }
      }
    }
    for (LexicalInfoContext context : contexts) {
      if (context.role() instanceof LexicalInfoContext.Thunk
          && !thunkTargets.contains(context.label())) {
        throw refused("source lexical Thunk lacks one constructor allocation site");
      }
    }
  }

  /**
   * Zero-capture {@code Thunk(Info)} window, mirroring native
   * {@code checkStrictThunk}: {@code new}/{@code dup}, the owned
   * {@code infos} load of a declared private zero-capture {@code Thunk}
   * scope row after the current method's own row, then the strict
   * initializer and a bounded result store. Anything else (a non-private,
   * forward-missing, wrong-geometry, or windowless target) refuses.
   */
  private static void checkStrictThunkWindow(FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.Op> code, int at,
      Map<Integer, LexicalInfoContext> contextByLabel,
      Map<Integer, FinishedModuleReplay.FinishedMethod> methodByLabel,
      Set<OpPosition> strictInits, Set<OpPosition> strictNews,
      Set<Integer> thunkTargets) {
    if (at < 6 || at + 1 >= code.size()
        || !(code.get(at - 6) instanceof FinishedModuleReplay.NewOp fresh)
        || !fresh.cls().equals("ghcjvm.rts.Thunk")
        || !(code.get(at - 5) instanceof FinishedModuleReplay.DupOp)
        || !code.get(at - 4).equals(new FinishedModuleReplay.LoadOp("aload", 0))
        || !(code.get(at - 3) instanceof FinishedModuleReplay.FieldOp table)
        || !table.op().equals("getfield") || !table.owner().equals(method.owner())
        || !table.name().equals("infos") || !table.descriptor().equals("[Lghcjvm/rts/Info;")
        || !(code.get(at - 2) instanceof FinishedModuleReplay.LdcIntOp target)
        || !code.get(at - 1).equals(new FinishedModuleReplay.ArrayOp("aaload"))
        || !(code.get(at + 1) instanceof FinishedModuleReplay.StoreOp stored)
        || !stored.op().equals("astore") || stored.slot() < 2
        || stored.slot() >= method.maxLocals()) {
      throw refused("strict Thunk allocation is not the exact infos constructor window");
    }
    if (!strictInits.add(new OpPosition(method, at))) {
      throw refused("strict Thunk allocation window is duplicated");
    }
    strictNews.add(new OpPosition(method, at - 6));
    checkFactoryTarget(method, contextByLabel, methodByLabel, target.value(), 0, 0,
        "strict thunk target geometry");
    thunkTargets.add(target.value());
  }

  /**
   * A factory scratch slot may reuse a captured bank array local only after
   * the copy it held is consumed by its one closure constructor: the stage
   * store must sit strictly after the consuming {@code <init>}. Anything at
   * or before consumption would replace the live captured array (or feed it
   * back as the staged value); a copy with no recorded consumption refuses
   * here as well, ahead of the one-constructor escape rule below.
   */
  private static void requireStageAfterConsumption(FinishedModuleReplay.FinishedMethod method,
      Map<CopyKey, CopyResult> copies, Map<CopyKey, Integer> copyConsumedAt,
      int slot, int stageIndex, String refusal) {
    for (Map.Entry<CopyKey, CopyResult> entry : copies.entrySet()) {
      // Reference comparison is exact here: every method reference cycled
      // through this map comes from the same parsed `methods` list passed
      // down to this check, so identity and equality coincide. This avoids
      // rehashing whole methods (record hashCode walks the op stream) per
      // factory site; verdicts are unchanged.
      if (entry.getKey().method() != method || entry.getValue().local() != slot) {
        continue;
      }
      Integer consumedAt = copyConsumedAt.get(entry.getKey());
      if (consumedAt == null || stageIndex < consumedAt) {
        throw refused(refusal);
      }
    }
  }

  /** Packs a factory stage (slot, index) pair into one long for cheap sets. */
  private static long stageKey(int slot, int index) {
    return ((long) slot << 32) | (index & 0xffffffffL);
  }

  /**
   * {@code (0,1)} capture window, mirroring native {@code checkFactoryThunk}
   * for {@code ofRef1}: the reference value staged through one ref scratch
   * slot, the owned {@code infos} load, then the admitted factory triple
   * and a bounded result store.
   */
  private static void checkOfRef1Window(FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.Op> code, int at,
      Map<Integer, LexicalInfoContext> contextByLabel,
      Map<Integer, FinishedModuleReplay.FinishedMethod> methodByLabel,
      Set<StagePos> factoryStages, Set<Integer> thunkTargets,
      Map<CopyKey, CopyResult> copies, Map<CopyKey, Integer> copyConsumedAt) {
    if (at < 6 || at + 1 >= code.size()
        || !(code.get(at - 6) instanceof FinishedModuleReplay.StoreOp staged)
        || !staged.op().equals("astore") || staged.slot() < 2
        || staged.slot() >= method.maxLocals()
        || !code.get(at - 5).equals(new FinishedModuleReplay.LoadOp("aload", 0))
        || !(code.get(at - 4) instanceof FinishedModuleReplay.FieldOp table)
        || !table.op().equals("getfield") || !table.owner().equals(method.owner())
        || !table.name().equals("infos") || !table.descriptor().equals("[Lghcjvm/rts/Info;")
        || !(code.get(at - 3) instanceof FinishedModuleReplay.LdcIntOp target)
        || !code.get(at - 2).equals(new FinishedModuleReplay.ArrayOp("aaload"))
        || !(code.get(at - 1) instanceof FinishedModuleReplay.LoadOp reloaded)
        || !reloaded.op().equals("aload") || reloaded.slot() != staged.slot()
        || !(code.get(at + 1) instanceof FinishedModuleReplay.StoreOp stored)
        || !stored.op().equals("astore") || stored.slot() < 2
        || stored.slot() >= method.maxLocals()) {
      throw refused("thunk factory window");
    }
    // The scratch stage slot may reuse a captured bank array local only after
    // that copy is consumed: an earlier stage astore would replace the live
    // captured array (or feed it back as the staged value).
    requireStageAfterConsumption(method, copies, copyConsumedAt, staged.slot(), at - 6,
        "thunk factory stage reuses a captured bank array local");
    checkFactoryTarget(method, contextByLabel, methodByLabel, target.value(), 0, 1,
        "factory thunk target geometry");
    factoryStages.add(new StagePos(method, staged.slot(), at - 6));
    factoryStages.add(new StagePos(method, staged.slot(), at - 1));
    thunkTargets.add(target.value());
  }

  /**
   * {@code (1,0)} capture window, mirroring native {@code checkFactoryThunk}
   * for {@code ofWord1}: the owned {@code infos} load, one single local
   * word load, then the admitted factory triple and a bounded result store.
   */
  private static void checkOfWord1Window(FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.Op> code, int at,
      Map<Integer, LexicalInfoContext> contextByLabel,
      Map<Integer, FinishedModuleReplay.FinishedMethod> methodByLabel,
      Set<Integer> thunkTargets) {
    if (at < 5 || at + 1 >= code.size()
        || !code.get(at - 5).equals(new FinishedModuleReplay.LoadOp("aload", 0))
        || !(code.get(at - 4) instanceof FinishedModuleReplay.FieldOp table)
        || !table.op().equals("getfield") || !table.owner().equals(method.owner())
        || !table.name().equals("infos") || !table.descriptor().equals("[Lghcjvm/rts/Info;")
        || !(code.get(at - 3) instanceof FinishedModuleReplay.LdcIntOp target)
        || !code.get(at - 2).equals(new FinishedModuleReplay.ArrayOp("aaload"))
        || !(code.get(at - 1) instanceof FinishedModuleReplay.LoadOp word)
        || !word.op().equals("lload") || word.slot() < 2
        || word.slot() + 1 >= method.maxLocals()
        || !(code.get(at + 1) instanceof FinishedModuleReplay.StoreOp stored)
        || !stored.op().equals("astore") || stored.slot() < 2
        || stored.slot() >= method.maxLocals()) {
      throw refused("thunk factory window");
    }
    checkFactoryTarget(method, contextByLabel, methodByLabel, target.value(), 1, 0,
        "factory thunk target geometry");
    thunkTargets.add(target.value());
  }

  /**
   * {@code (1,1)} capture window, mirroring native {@code checkFactoryThunk}
   * for {@code ofWord1Ref1}: the reference staged through one ref scratch
   * slot, the owned {@code infos} load, one word load plus the staged ref,
   * then the admitted factory triple and a bounded result store.
   */
  private static void checkOfWord1Ref1Window(FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.Op> code, int at,
      Map<Integer, LexicalInfoContext> contextByLabel,
      Map<Integer, FinishedModuleReplay.FinishedMethod> methodByLabel,
      Set<StagePos> factoryStages, Set<Integer> thunkTargets,
      Map<CopyKey, CopyResult> copies, Map<CopyKey, Integer> copyConsumedAt) {
    if (at < 7 || at + 1 >= code.size()
        || !(code.get(at - 7) instanceof FinishedModuleReplay.StoreOp staged)
        || !staged.op().equals("astore") || staged.slot() < 2
        || staged.slot() >= method.maxLocals()
        || !code.get(at - 6).equals(new FinishedModuleReplay.LoadOp("aload", 0))
        || !(code.get(at - 5) instanceof FinishedModuleReplay.FieldOp table)
        || !table.op().equals("getfield") || !table.owner().equals(method.owner())
        || !table.name().equals("infos") || !table.descriptor().equals("[Lghcjvm/rts/Info;")
        || !(code.get(at - 4) instanceof FinishedModuleReplay.LdcIntOp target)
        || !code.get(at - 3).equals(new FinishedModuleReplay.ArrayOp("aaload"))
        || !(code.get(at - 2) instanceof FinishedModuleReplay.LoadOp word)
        || !word.op().equals("lload") || word.slot() < 2
        || word.slot() + 1 >= method.maxLocals()
        || !(code.get(at - 1) instanceof FinishedModuleReplay.LoadOp reloaded)
        || !reloaded.op().equals("aload") || reloaded.slot() != staged.slot()
        || !(code.get(at + 1) instanceof FinishedModuleReplay.StoreOp stored)
        || !stored.op().equals("astore") || stored.slot() < 2
        || stored.slot() >= method.maxLocals()) {
      throw refused("thunk factory window");
    }
    // The scratch stage slot may reuse a captured bank array local only after
    // that copy is consumed: an earlier stage astore would replace the live
    // captured array (or feed it back as the staged value).
    requireStageAfterConsumption(method, copies, copyConsumedAt, staged.slot(), at - 7,
        "thunk factory stage reuses a captured bank array local");
    checkFactoryTarget(method, contextByLabel, methodByLabel, target.value(), 1, 1,
        "factory thunk target geometry");
    factoryStages.add(new StagePos(method, staged.slot(), at - 7));
    factoryStages.add(new StagePos(method, staged.slot(), at - 1));
    thunkTargets.add(target.value());
  }

  /** Private Thunk provenance plus incoming lane geometry, mirroring native. */
  private static void checkFactoryTarget(FinishedModuleReplay.FinishedMethod method,
      Map<Integer, LexicalInfoContext> contextByLabel,
      Map<Integer, FinishedModuleReplay.FinishedMethod> methodByLabel,
      int target, int wantW, int wantR, String refusal) {
    if (target < 0) {
      throw refused("lexical carrier " + refusal + " at " + method.name());
    }
    if (method.infos().size() != 1) {
      throw refused("lexical carrier " + refusal + " at " + method.name());
    }
    int current = method.infos().get(0).index();
    if (target <= current) {
      throw refused("lexical carrier " + refusal + " at " + method.name());
    }
    LexicalInfoContext context = contextByLabel.get(target);
    if (context == null || !context.owner().equals(method.binding())
        || !(context.role() instanceof LexicalInfoContext.Thunk shape)
        || shape.captureWords() != wantW || shape.captureRefs() != wantR) {
      throw refused("lexical carrier " + refusal + " at " + method.name());
    }
    FinishedModuleReplay.FinishedMethod targetMethod = methodByLabel.get(target);
    if (targetMethod == null || targetMethod.infos().size() != 1) {
      throw refused("lexical carrier " + refusal + " at " + method.name());
    }
    FinishedModuleReplay.MethodInfo info = targetMethod.infos().get(0);
    boolean zero = wantW == 0 && wantR == 0;
    if (info.kind() != FinishedModuleReplay.InfoKind.THUNK
        || info.incomingW() != wantW || info.incomingR() != wantR
        || (zero
            ? (info.formalArity() != 0 || info.savedW() != 0 || info.savedR() != 0
                || info.captureWordsFullWidth())
            : (info.formalArity() != wantW + wantR))) {
      throw refused("lexical carrier " + refusal + " at " + method.name());
    }
  }

  /**
   * Per-allocation direct constructor window, mirroring native {@code checkDirectCtor}:
   * new/dup, the own cons-table load of a typed constructor row whose derived pair
   * matches the allocated class, then straight value operands into the matching
   * {@code <init>}. A class admitted elsewhere in the table never authorizes a wrong
   * target, an out-of-range target, a mismatched layout, or a windowless allocation.
   * Captured-array Thunk/Con$ConN windows above are unchanged.
   */
  private static void checkDirectAllocationWindow(FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.Op> code, int at, String cls,
      List<ConstructorLayoutContext> constructorLayouts) {
    if (at + 6 >= code.size()
        || !code.get(at + 1).equals(new FinishedModuleReplay.DupOp())
        || !code.get(at + 2).equals(new FinishedModuleReplay.LoadOp("aload", 0))
        || !(code.get(at + 3) instanceof FinishedModuleReplay.FieldOp table)
        || !table.op().equals("getfield") || !table.owner().equals(method.owner())
        || !table.name().equals("cons") || !table.descriptor().equals("[Lghcjvm/rts/Info;")
        || !(code.get(at + 4) instanceof FinishedModuleReplay.LdcIntOp target)
        || !code.get(at + 5).equals(new FinishedModuleReplay.ArrayOp("aaload"))) {
      throw refused("direct constructor allocation is not the exact cons-table window");
    }
    if (constructorLayouts == null
        || target.value() < 0 || target.value() >= constructorLayouts.size()) {
      throw refused("direct constructor target index is outside the source constructor table");
    }
    String[] want = directShapeFor(constructorLayouts.get(target.value()));
    if (want == null || !want[0].equals(cls)) {
      throw refused("direct constructor target layout does not derive the allocated class");
    }
    int end = -1;
    for (int j = at + 6; j < code.size(); j++) {
      if (code.get(j) instanceof FinishedModuleReplay.InvokeOp init
          && init.op().equals("invokespecial") && init.name().equals("<init>")) {
        end = j;
        break;
      }
    }
    if (end < 0) {
      throw refused("direct constructor allocation has no constructor transfer");
    }
    FinishedModuleReplay.InvokeOp init = (FinishedModuleReplay.InvokeOp) code.get(end);
    if (!init.owner().equals(cls) || !init.descriptor().equals(want[1])) {
      throw refused("direct constructor transfer disagrees with the derived class and descriptor");
    }
    for (int j = at + 6; j < end; j++) {
      if (!isStraightValueOp(code.get(j))) {
        throw refused("direct constructor transfer is not straight");
      }
    }
  }

  /** Direct class/descriptor derived from one int/lifted-only layout, else null. */
  private static String[] directShapeFor(ConstructorLayoutContext layout) {
    // See ConstructorLayoutContext.bankCounts: one pass replaces the
    // three streams below; a foreign representation leaves the counts
    // short of the table size, which returns null as before.
    int[] banks = layout.bankCounts();
    if (banks[0] + banks[1] != layout.fieldReps().size()) {
      return null;
    }
    int words = banks[0];
    int refs = banks[1];
    if (words == 0 && refs == 0) {
      return new String[]{"ghcjvm.rts.Con$C0", "(Lghcjvm/rts/Info;)V"};
    } else if (words == 1 && refs == 0) {
      return new String[]{"ghcjvm.rts.Con$W1", "(Lghcjvm/rts/Info;J)V"};
    } else if (words == 2 && refs == 0) {
      return new String[]{"ghcjvm.rts.Con$W2", "(Lghcjvm/rts/Info;JJ)V"};
    } else if (words == 0 && refs == 1) {
      return new String[]{"ghcjvm.rts.Con$R1", "(Lghcjvm/rts/Info;Ljava/lang/Object;)V"};
    } else if (words == 0 && refs == 2) {
      return new String[]{"ghcjvm.rts.Con$R2",
          "(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V"};
    } else if (words == 1 && refs == 1) {
      return new String[]{"ghcjvm.rts.Con$W1R1", "(Lghcjvm/rts/Info;JLjava/lang/Object;)V"};
    }
    return null;
  }

  /** Straight value operands admit no label, branch, or method-return op. */
  private static boolean isStraightValueOp(FinishedModuleReplay.Op op) {
    return !(op instanceof FinishedModuleReplay.LabelOp)
        && !(op instanceof FinishedModuleReplay.GotoOp)
        && !(op instanceof FinishedModuleReplay.IfNeOp)
        && !(op instanceof FinishedModuleReplay.IfEqOp)
        && !(op instanceof FinishedModuleReplay.IfLtOp)
        && !(op instanceof FinishedModuleReplay.AReturnOp);
  }

  private static boolean isWordCapture(FinishedModuleReplay.InvokeOp call) {
    return call.op().equals("invokestatic") && call.owner().equals("ghcjvm.rts.HeapClosureOps")
        && call.name().equals("captureWords") && call.descriptor().equals(WORD_CAPTURE);
  }

  private static boolean isRefCapture(FinishedModuleReplay.InvokeOp call) {
    return call.op().equals("invokestatic") && call.owner().equals("ghcjvm.rts.HeapClosureOps")
        && call.name().equals("captureRefs") && call.descriptor().equals(REF_CAPTURE);
  }

  /**
   * Direct constructor shapes derived from int/lifted-only source layouts, mirroring the
   * native ModuleLexicalThunkMethods shape map. Layouts containing any other representation
   * derive no direct pair; anything outside the six direct shapes stays on Con$ConN.
   */
  private static Map<String, String> directConstructorShapes(
      List<ConstructorLayoutContext> constructorLayouts) {
    Map<String, String> shapes = new HashMap<>(
        constructorLayouts == null ? 4 : constructorLayouts.size() * 2 + 1);
    if (constructorLayouts == null) return shapes;
    for (ConstructorLayoutContext layout : constructorLayouts) {
      // See ConstructorLayoutContext.bankCounts.
      int[] banks = layout.bankCounts();
      if (banks[0] + banks[1] != layout.fieldReps().size()) {
        continue;
      }
      int words = banks[0];
      int refs = banks[1];
      if (words == 0 && refs == 0) {
        shapes.put("ghcjvm.rts.Con$C0", "(Lghcjvm/rts/Info;)V");
      } else if (words == 1 && refs == 0) {
        shapes.put("ghcjvm.rts.Con$W1", "(Lghcjvm/rts/Info;J)V");
      } else if (words == 2 && refs == 0) {
        shapes.put("ghcjvm.rts.Con$W2", "(Lghcjvm/rts/Info;JJ)V");
      } else if (words == 0 && refs == 1) {
        shapes.put("ghcjvm.rts.Con$R1", "(Lghcjvm/rts/Info;Ljava/lang/Object;)V");
      } else if (words == 0 && refs == 2) {
        shapes.put("ghcjvm.rts.Con$R2",
            "(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V");
      } else if (words == 1 && refs == 1) {
        shapes.put("ghcjvm.rts.Con$W1R1", "(Lghcjvm/rts/Info;JLjava/lang/Object;)V");
      }
    }
    return shapes;
  }

  /** Captured-array carriers plus exactly the layout-derived direct shape classes. */
  private static Set<String> admittedAllocationClasses(
      List<ConstructorLayoutContext> constructorLayouts) {
    Set<String> admitted = new HashSet<>(Set.of("ghcjvm.rts.Thunk", "ghcjvm.rts.Con$ConN"));
    admitted.addAll(directConstructorShapes(constructorLayouts).keySet());
    return admitted;
  }

  private static boolean allowedConstructor(FinishedModuleReplay.InvokeOp call,
      List<ConstructorLayoutContext> constructorLayouts) {
    if (!call.name().equals("<init>") || !call.op().equals("invokespecial")) return false;
    if (call.owner().equals("ghcjvm.rts.Thunk")) {
      return call.descriptor().equals(ARRAY_THUNK_CTOR)
          || call.descriptor().equals(STRICT_THUNK_CTOR);
    }
    if (call.owner().equals("ghcjvm.rts.Con$ConN")) {
      return call.descriptor().equals("(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V");
    }
    String expected = directConstructorShapes(constructorLayouts).get(call.owner());
    return expected != null && call.descriptor().equals(expected);
  }

  private static FinishedModuleReplay.FinishedRefused refused(String message) {
    return new FinishedModuleReplay.FinishedRefused(message);
  }

  /** Validated local-function labels by owner for the anchored lexical placement seam. */
  private static Map<FinishedModuleReplay.Binding, Set<Integer>> localLabelsByOwner(
      List<LocalFunctionInfoContext> localFunctions) {
    Map<FinishedModuleReplay.Binding, Set<Integer>> byOwner =
        new LinkedHashMap<>(localFunctions.size() * 2 + 1);
    for (LocalFunctionInfoContext context : localFunctions) {
      byOwner.computeIfAbsent(context.owner(), ignored -> new HashSet<>(4))
          .add(context.label());
    }
    return Map.copyOf(byOwner);
  }

  private record CopyKey(FinishedModuleReplay.FinishedMethod method, int operation) {}

  private record CopyResult(FinishedModuleReplay.FinishedMethod method, int prefix, int local) {}

  private record OpPosition(FinishedModuleReplay.FinishedMethod method, int index) {}


  private record StagePos(FinishedModuleReplay.FinishedMethod method, int slot, int index) {}

  private record ReadKey(FinishedModuleReplay.Binding owner, int entryLabel, int literalIndex) {}
}
