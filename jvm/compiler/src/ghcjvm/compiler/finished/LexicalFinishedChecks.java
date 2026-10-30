// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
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
    Map<Integer, LexicalInfoContext> byLabel = new HashMap<>();
    for (LexicalInfoContext context : contexts) byLabel.put(context.label(), context);
    Map<Integer, FinishedModuleReplay.FinishedMethod> methodByLabel = new HashMap<>();
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      if (method.infos().size() != 1) throw refused("lexical method must declare one Info");
      FinishedModuleReplay.MethodInfo info = method.infos().get(0);
      if (methodByLabel.put(info.index(), method) != null) {
        throw refused("module lexical Info index is duplicated");
      }
    }
    Set<FinishedModuleReplay.Binding> contextualOwners = new HashSet<>();
    for (LexicalInfoContext context : contexts) contextualOwners.add(context.owner());
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      if (contextualOwners.contains(method.binding())) {
        checkExactFrameReservation(method, constructorLayouts);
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
    boolean valid;
    if (context.role() instanceof LexicalInfoContext.Thunk thunk) {
      valid = info.kind() == FinishedModuleReplay.InfoKind.THUNK
          && info.formalArity() == thunk.factoryFormalArity()
          && info.incomingW() == thunk.captureWords()
          && info.incomingR() == thunk.captureRefs()
          && info.savedW() == thunk.captureWords()
          && info.savedR() == thunk.captureRefs()
          && info.captureWordsFullWidth() == (thunk.captureWords() != 0);
    } else if (context.role() instanceof LexicalInfoContext.Resume resume) {
      valid = info.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT
          && info.formalArity() == 1
          && info.incomingW() == 0 && info.incomingR() == 1
          && info.savedW() == resume.savedWords() && info.savedR() == resume.savedRefs()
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
        || !reserved.name().equals(branch.target())
        || countCall(method, FIBER, "reserveCurrentSegment") != 1
        || countCall(method, FIBER, "reserve") != 0) {
      throw refused("resume lacks its one bounded stable-segment reservation prefix");
    }
    int at = 10;
    expect(method, at++, new FinishedModuleReplay.LoadOp("aload", 1));
    expect(method, at++, new FinishedModuleReplay.InvokeOp(
        "invokevirtual", FIBER, "popR", "()Ljava/lang/Object;"));
    expect(method, at++, new FinishedModuleReplay.PopOp());
    Set<Integer> localWords = new HashSet<>();
    Set<Integer> localRefs = new HashSet<>();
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
    for (int word : localWords) {
      for (int other : localWords) {
        if (word != other && (word == other + 1 || other == word + 1)) {
          throw refused("resume saved word locals overlap their two-slot lanes");
        }
      }
      if (localRefs.contains(word) || localRefs.contains(word + 1)) {
        throw refused("resume saved word and REF locals overlap");
      }
      for (int i = 0; i < code.size(); i++) {
        FinishedModuleReplay.Op op = code.get(i);
        if (op instanceof FinishedModuleReplay.InvokeOp call
            && call.owner().equals("ghcjvm.rts.HeapClosureOps")
            && (call.name().equals("captureWords") || call.name().equals("captureRefs"))) {
          if (i + 1 < code.size() && code.get(i + 1) instanceof FinishedModuleReplay.StoreOp store
              && store.op().equals("astore")
              && (store.slot() == word || store.slot() == word + 1)) {
            throw refused("copied array local overlaps a saved two-slot word");
          }
        }
      }
    }
    for (int ref : localRefs) {
      for (int i = 0; i < code.size(); i++) {
        FinishedModuleReplay.Op op = code.get(i);
        if (op instanceof FinishedModuleReplay.InvokeOp call
            && call.owner().equals("ghcjvm.rts.HeapClosureOps")
            && (call.name().equals("captureWords") || call.name().equals("captureRefs"))) {
          if (i + 1 < code.size() && code.get(i + 1) instanceof FinishedModuleReplay.StoreOp store
              && store.op().equals("astore") && store.slot() == ref) {
            throw refused("copied array local aliases a saved REF local");
          }
        }
      }
    }
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof FinishedModuleReplay.InvokeOp call)
          || !call.owner().equals("ghcjvm.rts.HeapClosureOps")
          || !(call.name().equals("captureWords") || call.name().equals("captureRefs"))
          || i + 1 >= code.size()
          || !(code.get(i + 1) instanceof FinishedModuleReplay.StoreOp store)
          || !store.op().equals("astore")) continue;
      if (localRefs.contains(store.slot()) || localWords.contains(store.slot())
          || localWords.contains(store.slot() - 1)) {
        throw refused("copied bank local overlaps a saved resume local");
      }
    }
    if (countCall(method, FIBER, "popR") != resume.savedRefs() + 1
        || countCall(method, FIBER, "popW") != resume.savedWords()) {
      throw refused("resume physical pop counts disagree with source saved banks");
    }
  }

  /** Exact source-owner frame budget, with only the initial reservation branch permitted. */
  private static void checkExactFrameReservation(FinishedModuleReplay.FinishedMethod method,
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
        || !ready.name().equals(branch.target())
        || countCall(method, FIBER, reserveName) != 1
        || countCall(method, FIBER, otherReserve) != 0
        || countCall(method, FIBER, "reserveFailed") != 1) {
      throw refused("contextual owner lacks its one role-correct reservation failure prefix");
    }
    long pushW = countCall(method, FIBER, "pushW");
    long pushR = countCall(method, FIBER, "pushR");
    long pushInfo = countCall(method, FIBER, "pushInfo");
    if (pushW > 64 || pushR + pushInfo > 64
        || reserveW.value() != pushW || reserveR.value() != pushR + pushInfo) {
      throw refused("contextual owner reserve operands do not equal its complete push budget");
    }
    long labels = code.stream().filter(op -> op instanceof FinishedModuleReplay.LabelOp).count();
    long ifNe = code.stream().filter(op -> op instanceof FinishedModuleReplay.IfNeOp).count();
    long otherBranches = code.stream().filter(op -> op instanceof FinishedModuleReplay.GotoOp
        || op instanceof FinishedModuleReplay.IfEqOp || op instanceof FinishedModuleReplay.IfLtOp).count();
    long returns = code.stream().filter(op -> op instanceof FinishedModuleReplay.IReturnOp).count();
    long otherReturns = code.stream().filter(op -> op instanceof FinishedModuleReplay.AReturnOp
        || op instanceof FinishedModuleReplay.ReturnOp).count();
    if (labels != 2 || ifNe != 1 || otherBranches != 0 || returns != 2 || otherReturns != 0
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
    return allowedConstructor(call, constructorLayouts);
  }

  private static void expect(FinishedModuleReplay.FinishedMethod method, int index,
      FinishedModuleReplay.Op expected) {
    if (index >= method.code().size() || !method.code().get(index).equals(expected)) {
      throw refused("resume saved-bank pop order disagrees with its source lane geometry");
    }
  }

  private static long countCall(FinishedModuleReplay.FinishedMethod method,
      String owner, String name) {
    return method.code().stream().filter(op -> op instanceof FinishedModuleReplay.InvokeOp call
        && call.owner().equals(owner) && call.name().equals(name)).count();
  }

  private static void checkBodyLiteralReads(List<FinishedModuleReplay.FinishedMethod> methods,
      List<BodyLiteralContext> literals) {
    Map<ReadKey, Integer> expected = new HashMap<>();
    for (BodyLiteralContext literal : literals) {
      for (BodyLiteralContext.Use use : literal.uses()) {
        expected.merge(new ReadKey(use.owner(), use.entryLabel(), literal.index()), 1, Integer::sum);
      }
    }
    Map<ReadKey, Integer> actual = new HashMap<>();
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
    Map<CopyKey, CopyResult> copies = new LinkedHashMap<>();
    Set<CopyKey> consumedCopies = new HashSet<>();
    Set<OpPosition> copiedArrayLoads = new HashSet<>();
    Set<OpPosition> constructedArrayClosures = new HashSet<>();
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
    Set<Integer> thunkTargets = new HashSet<>();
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
          if (word.prefix() != layout.wordFields()
              || refs.prefix() != layout.referenceFields()) {
          throw refused("Con$ConN captured bank prefixes disagree with its source field layout");
          }
        }
      }
    }
    for (CopyKey index : copies.keySet()) {
      if (!consumedCopies.contains(index)) {
        throw refused("captured Fiber bank prefix escapes its one approved closure constructor");
      }
    }
    Set<CopyLocal> copiedArrayLocals = new HashSet<>();
    for (CopyResult result : copies.values()) {
      copiedArrayLocals.add(new CopyLocal(result.method(), result.local()));
    }
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      List<FinishedModuleReplay.Op> code = method.code();
      for (int i = 0; i < code.size(); i++) {
        FinishedModuleReplay.Op op = code.get(i);
        if (op instanceof FinishedModuleReplay.LoadOp load && load.op().equals("aload")
            && copiedArrayLocals.contains(new CopyLocal(method, load.slot()))
            && !copiedArrayLoads.contains(new OpPosition(method, i))) {
          throw refused("captured Fiber bank array is read outside its one closure constructor");
        }
        if (op instanceof FinishedModuleReplay.StoreOp store && store.op().equals("astore")
            && copiedArrayLocals.contains(new CopyLocal(method, store.slot()))) {
          boolean copyResult = i > 0 && code.get(i - 1) instanceof FinishedModuleReplay.InvokeOp call
              && call.owner().equals("ghcjvm.rts.HeapClosureOps")
                  && (call.name().equals("captureWords") || call.name().equals("captureRefs"));
          if (!copyResult) throw refused("captured Fiber bank local is overwritten outside its capture helper");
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
            && !constructedArrayClosures.contains(new OpPosition(method, i))) {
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
    if (layout.fieldReps().stream()
        .anyMatch(rep -> !rep.equals("int") && !rep.equals("lifted"))) {
      return null;
    }
    int words = layout.wordFields();
    int refs = layout.referenceFields();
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
    Map<String, String> shapes = new HashMap<>();
    if (constructorLayouts == null) return shapes;
    for (ConstructorLayoutContext layout : constructorLayouts) {
      if (layout.fieldReps().stream()
          .anyMatch(rep -> !rep.equals("int") && !rep.equals("lifted"))) {
        continue;
      }
      int words = layout.wordFields();
      int refs = layout.referenceFields();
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
    if (call.owner().equals("ghcjvm.rts.Thunk")
        || call.owner().equals("ghcjvm.rts.Con$ConN")) {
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
    Map<FinishedModuleReplay.Binding, Set<Integer>> byOwner = new LinkedHashMap<>();
    for (LocalFunctionInfoContext context : localFunctions) {
      byOwner.computeIfAbsent(context.owner(), ignored -> new HashSet<>())
          .add(context.label());
    }
    return Map.copyOf(byOwner);
  }

  private record CopyKey(FinishedModuleReplay.FinishedMethod method, int operation) {}

  private record CopyResult(FinishedModuleReplay.FinishedMethod method, int prefix, int local) {}

  private record CopyLocal(FinishedModuleReplay.FinishedMethod method, int slot) {}

  private record OpPosition(FinishedModuleReplay.FinishedMethod method, int index) {}

  private record ReadKey(FinishedModuleReplay.Binding owner, int entryLabel, int literalIndex) {}
}
