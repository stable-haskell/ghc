// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.Set;

/** Physical Info joins for the source-owned algebraic Function profile. */
final class AlgebraicFinishedChecks {
  private AlgebraicFinishedChecks() {}

  static boolean isContextualOp(FinishedModuleReplay.FinishedMethod method,
      List<AlgebraicInfoContext> contexts, FinishedModuleReplay.Op op) {
    if (!(op instanceof FinishedModuleReplay.InvokeOp call)
        || !call.op().equals("invokestatic")
        || !call.owner().equals("ghcjvm.rts.HeapClosureOps")) return false;
    if (!(call.name().equals("captureWords") && call.descriptor().equals("([JI)[J"))
        && !(call.name().equals("captureRefs")
            && call.descriptor().equals("([Ljava/lang/Object;I)[Ljava/lang/Object;"))) return false;
    if (method.infos().size() != 1 || !method.binding().equals(contexts.getFirst().owner())) return false;
    int label = method.infos().getFirst().index();
    return contexts.stream().anyMatch(context -> context.label() == label
        && (context.role() instanceof AlgebraicInfoContext.Resume
            || context.role() instanceof AlgebraicInfoContext.Thunk thunk && thunk.captureRefs() == 2));
  }

  static void verifyModule(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts) {
    verifyInfoContexts(methods, contexts);
    verifyMethodWindows(methods, contexts, null);
  }

  static void verifyModule(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts,
      List<ConstructorLayoutContext> constructorLayouts) {
    verifyInfoContexts(methods, contexts);
    checkTreeTagTable(constructorLayouts);
    verifyMethodWindows(methods, contexts, constructorLayouts);
  }

  private static void verifyMethodWindows(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts,
      List<ConstructorLayoutContext> constructorLayouts) {
    int entry = AlgebraicInfoContext.publicEntryIndices(contexts, methods)
        .get(contexts.getFirst().owner());
    Map<Integer, FinishedModuleReplay.FinishedMethod> methodByIndex = new HashMap<>();
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      if (method.infos().size() == 1) methodByIndex.put(method.infos().getFirst().index(), method);
    }
    checkMethod(methodByIndex.get(entry), "entry", 2, List.of("lexical_reserved"), constructorLayouts);
    checkMethod(methodByIndex.get(entry + 1), "resume", 10,
        List.of("tree_alt0", "tree_alt1", "tree_branch_ready"), constructorLayouts);
    checkMethod(methodByIndex.get(entry + 2), "outer thunk", 9,
        List.of("lexical_reserved"), constructorLayouts);
    checkMethod(methodByIndex.get(entry + 3), "first child thunk", 6,
        List.of("lexical_reserved"), constructorLayouts);
    checkMethod(methodByIndex.get(entry + 4), "second child thunk", 6,
        List.of("lexical_reserved"), constructorLayouts);
  }

  static void verifyInfoContexts(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts) {
    if (methods == null || contexts == null || contexts.isEmpty()) {
      throw refused("algebraic verification requires module methods and source contexts");
    }
    checkDuplicateInfoIndices(methods);
    if (!(contexts.getFirst().role() instanceof AlgebraicInfoContext.Resume resume)) {
      throw refused("algebraic Function profile requires its public-entry case resume");
    }
    int entryLabel = resume.entryLabel();
    Set<Integer> sourceLabels = new HashSet<>();
    for (AlgebraicInfoContext context : contexts) sourceLabels.add(context.label());
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      checkInfoOwnership(method, contexts.getFirst().owner(), entryLabel, sourceLabels);
    }
    Map<FinishedModuleReplay.Binding, Integer> entries =
        AlgebraicInfoContext.publicEntryIndices(contexts, methods);
    AlgebraicInfoContext.validatePlacement(contexts, entries);
    int entry = entries.get(contexts.getFirst().owner());
    AlgebraicInfoContext.methodPositions(contexts, methods);
    Map<Integer, AlgebraicInfoContext> byLabel = new HashMap<>();
    for (AlgebraicInfoContext context : contexts) byLabel.put(context.label(), context);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      if (!method.binding().equals(contexts.getFirst().owner())) continue;
      if (method.infos().size() != 1) throw refused("algebraic physical method must declare one Info");
      FinishedModuleReplay.MethodInfo info = method.infos().getFirst();
      AlgebraicInfoContext context = byLabel.get(info.index());
      if (context == null) continue;
      if (!method.name().equals("b" + context.label()) || info.index() != context.infoIndex()) {
        throw refused("algebraic source row disagrees with physical method name or Info label");
      }
      if (context.role() instanceof AlgebraicInfoContext.Thunk thunk) {
        if (info.kind() != FinishedModuleReplay.InfoKind.THUNK
            || info.formalArity() != thunk.captureRefs()
            || info.incomingW() != 0 || info.incomingR() != thunk.captureRefs()
            || info.savedW() != 0 || info.savedR() != thunk.captureRefs()
            || info.captureWordsFullWidth()) {
          throw refused("algebraic thunk Info geometry disagrees with captured source references");
        }
      } else if (context.role() instanceof AlgebraicInfoContext.Resume) {
        if (info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT
            || info.formalArity() != 1 || info.incomingW() != 0 || info.incomingR() != 1
            || info.savedW() != 0 || info.savedR() != 0 || info.captureWordsFullWidth()) {
          throw refused("algebraic resume Info geometry disagrees with its incoming value");
        }
      } else {
        throw refused("unknown algebraic physical role");
      }
    }
    long publicEntries = methods.stream().filter(method -> method.binding().equals(contexts.getFirst().owner()))
        .flatMap(method -> method.infos().stream())
        .filter(info -> info.index() == entry && info.kind() == FinishedModuleReplay.InfoKind.FUNCTION)
        .count();
    if (publicEntries != 1) throw refused("algebraic source owner lacks its unique public Function Info");
  }

  /** Every physical Info index is globally unique across the module. */
  private static void checkDuplicateInfoIndices(List<FinishedModuleReplay.FinishedMethod> methods) {
    Map<Integer, String> first = new HashMap<>();
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      for (FinishedModuleReplay.MethodInfo info : method.infos()) {
        String owner = first.putIfAbsent(info.index(), method.name());
        if (owner != null) {
          throw refused("algebraic info index " + info.index()
              + " is duplicated across physical methods " + owner + " and " + method.name());
        }
      }
    }
  }

  /**
   * Owner binding, method name, and Info index must resolve to the source
   * table before the bijection runs: foreign bindings carry no source Info,
   * and owner methods carry only the public entry or a source-row Info.
   * Branch-arm interiors are never method-level Infos.
   */
  private static void checkInfoOwnership(FinishedModuleReplay.FinishedMethod method,
      FinishedModuleReplay.Binding owner, int entry, Set<Integer> sourceLabels) {
    if (!method.binding().equals(owner)) {
      for (FinishedModuleReplay.MethodInfo info : method.infos()) {
        if (info.index() == entry || sourceLabels.contains(info.index())) {
          throw refused("algebraic source Info " + info.index()
              + " is bound to non-source owner " + method.binding().name());
        }
      }
      return;
    }
    if (method.infos().size() != 1) throw refused("algebraic physical method must declare one Info");
    FinishedModuleReplay.MethodInfo info = method.infos().getFirst();
    if (!method.name().equals("b" + info.index())) {
      throw refused("algebraic Info placement mismatches the source table: method "
          + method.name() + " carries Info " + info.index());
    }
    if (info.index() != entry && !sourceLabels.contains(info.index())) {
      throw refused("algebraic branch-arm Info " + info.index()
          + " is not a source method Info for owner " + owner.name());
    }
  }

  private record CallKey(String owner, String name, String descriptor) {}

  private static void checkMethod(FinishedModuleReplay.FinishedMethod method,
      String role, int maxLocals, List<String> expectedLabels,
      List<ConstructorLayoutContext> constructorLayouts) {
    if (method == null || method.maxLocals() != maxLocals) {
      throw refused("algebraic " + role + " method or local geometry is missing");
    }
    List<String> labels = method.code().stream()
        .filter(FinishedModuleReplay.LabelOp.class::isInstance)
        .map(FinishedModuleReplay.LabelOp.class::cast)
        .map(FinishedModuleReplay.LabelOp::name).toList();
    if (!labels.equals(prepend(method.name(), expectedLabels))) {
      throw refused("algebraic " + role + " control labels disagree");
    }
    Map<CallKey, Integer> calls = new LinkedHashMap<>();
    for (FinishedModuleReplay.Op op : method.code()) {
      if (op instanceof FinishedModuleReplay.InvokeOp call) {
        calls.merge(new CallKey(call.owner(), call.name(), call.descriptor()), 1, Integer::sum);
      }
    }
    switch (role) {
      case "entry" -> {
        expectCalls(calls, Map.of(
            new CallKey("ghcjvm.rts.Fiber", "reserve", "(II)Z"), 1,
            new CallKey("ghcjvm.rts.Fiber", "reserveFailed", "()I"), 1,
            new CallKey("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"), 1));
        if (method.code().size() != 18
            || !method.code().get(2).equals(new FinishedModuleReplay.LdcIntOp(0))
            || !method.code().get(3).equals(new FinishedModuleReplay.LdcIntOp(1))
            || !method.code().get(13).equals(new FinishedModuleReplay.LdcIntOp(method.infos().getFirst().index() + 1))
            || !method.code().get(16).equals(new FinishedModuleReplay.LdcIntOp(1))) {
          throw refused("algebraic entry does not reserve/push its source resume before ENTER");
        }
      }
      case "resume" -> {
        checkTagDispatchWords(method, constructorLayouts);
        checkResumePushGeometry(method);
        expectCalls(calls, Map.ofEntries(
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"), 2),
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "takeR", "(I)Ljava/lang/Object;"), 128),
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"), 1),
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "reserveFailed", "()I"), 1),
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"), 2),
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"), 2),
            Map.entry(new CallKey("ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;"), 2),
            Map.entry(new CallKey("ghcjvm.rts.Apply", "applyRef", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"), 1),
            Map.entry(new CallKey("ghcjvm.rts.Thunk", "<init>", "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"), 1),
            Map.entry(new CallKey("ghcjvm.rts.HeapClosureOps", "captureWords", "([JI)[J"), 1),
            Map.entry(new CallKey("ghcjvm.rts.HeapClosureOps", "captureRefs", "([Ljava/lang/Object;I)[Ljava/lang/Object;"), 1),
            Map.entry(new CallKey("ghcjvm.rts.Con$W1", "<init>", "(Lghcjvm/rts/Info;J)V"), 2),
            Map.entry(new CallKey("ghcjvm.rts.HeapClosureOps", "constructorSizeWords", "(Lghcjvm/rts/Info;)I"), 2),
            Map.entry(new CallKey("ghcjvm.rts.AllocationCharge", "chargeAfterSuccess", "(Lghcjvm/rts/Fiber;J)V"), 2)));
        expectNew(method, List.of("ghcjvm.rts.Con$W1", "ghcjvm.rts.Thunk", "ghcjvm.rts.Con$W1"));
        checkCapturedThunkAllocations(method, List.of(method.infos().getFirst().index() + 1));
        checkCaptureCopies(method, List.of(2));
        int reserve = invokeAt(method, "reserveCurrentSegment");
        int leafLabel = labelPosition(method, "tree_alt0");
        int branchLabel = labelPosition(method, "tree_alt1");
        int branchReady = labelPosition(method, "tree_branch_ready");
        int leafPop = nthInvokeAt(method, "popR", 0);
        int branchPop = nthInvokeAt(method, "popR", 1);
        if (reserve < 0 || branchPop <= reserve || !hasReserve(method.code(), reserve, 0, 4, "tree_branch_ready")) {
          throw refused("algebraic Branch arm does not reserve its complete frame before pop/allocation");
        }
        if (!(leafLabel < leafPop && leafPop < branchLabel)
            || !(branchLabel < reserve && reserve < branchReady && branchReady < branchPop)) {
          throw refused("Leaf and Branch pops must remain in their own source arms, with Branch reserve ready first");
        }
        checkForwardDispatch(method);
        checkClearRuns(method, 2);
      }
      case "outer thunk" -> {
        expectCalls(calls, Map.ofEntries(
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "reserve", "(II)Z"), 1),
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "reserveFailed", "()I"), 1),
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "takeR", "(I)Ljava/lang/Object;"), 64),
            Map.entry(new CallKey("ghcjvm.rts.HeapClosureOps", "captureWords", "([JI)[J"), 2),
            Map.entry(new CallKey("ghcjvm.rts.HeapClosureOps", "captureRefs", "([Ljava/lang/Object;I)[Ljava/lang/Object;"), 2),
            Map.entry(new CallKey("ghcjvm.rts.Thunk", "<init>", "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"), 2),
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"), 2),
            Map.entry(new CallKey("ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;"), 2),
            Map.entry(new CallKey("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"), 2),
            Map.entry(new CallKey("ghcjvm.rts.Apply", "applyRef", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"), 1)));
        expectNew(method, List.of("ghcjvm.rts.Thunk", "ghcjvm.rts.Thunk"));
        int firstChild = method.infos().getFirst().index() + 1;
        checkCapturedThunkAllocations(method, List.of(firstChild, firstChild + 1));
        checkCaptureCopies(method, List.of(1, 1));
        checkClearRuns(method, 1);
      }
      case "first child thunk", "second child thunk" -> {
        expectCalls(calls, Map.of(
            new CallKey("ghcjvm.rts.Fiber", "reserve", "(II)Z"), 1,
            new CallKey("ghcjvm.rts.Fiber", "reserveFailed", "()I"), 1,
            new CallKey("ghcjvm.rts.Fiber", "takeR", "(I)Ljava/lang/Object;"), 64));
        expectNew(method, List.of());
        if (!method.code().get(method.code().size() - 3).equals(
            new FinishedModuleReplay.FieldOp("putfield", "ghcjvm.rts.Fiber", "next", "Lghcjvm/rts/Info;"))
            || !method.code().getLast().equals(new FinishedModuleReplay.IReturnOp())
            || !method.code().get(method.code().size() - 2).equals(new FinishedModuleReplay.LdcIntOp(0))) {
          throw refused("algebraic recursive child does not publish next and CONTINUE");
        }
        checkClearRuns(method, 1);
      }
      default -> throw refused("unknown algebraic method role");
    }
  }

  private static void checkTreeTagTable(List<ConstructorLayoutContext> layouts) {
    if (layouts == null) throw refused("algebraic tree tag validation needs constructor layouts");
    List<ConstructorLayoutContext> leaf = layouts.stream()
        .filter(row -> row.identity().entity().equals("constructor")
            && row.identity().unit().equals("main") && row.identity().module().equals("Main")
            && row.identity().name().equals("Leaf") && row.identity().ns().equals("d"))
        .toList();
    List<ConstructorLayoutContext> branch = layouts.stream()
        .filter(row -> row.identity().entity().equals("constructor")
            && row.identity().unit().equals("main") && row.identity().module().equals("Main")
            && row.identity().name().equals("Branch") && row.identity().ns().equals("d"))
        .toList();
    if (leaf.size() != 1 || branch.size() != 1
        || leaf.getFirst().tag() != 1 || !leaf.getFirst().fieldReps().equals(List.of("lifted"))
        || branch.getFirst().tag() != 2
        || !branch.getFirst().fieldReps().equals(List.of("lifted", "lifted"))) {
      throw refused("algebraic case dispatch disagrees with the full Leaf/Branch constructor table rows: "
          + leaf + " / " + branch);
    }
  }

  /**
   * Exact static call-word prefix of the source tag dispatch: the scrutinee
   * word load, the constructor tag read, and the canonical long-word
   * comparison selecting exactly the Leaf and Branch alternatives.
   */
  private static void checkTagDispatchWords(FinishedModuleReplay.FinishedMethod method,
      List<ConstructorLayoutContext> layouts) {
    Long leafTag = null;
    if (layouts != null) {
      leafTag = (long) layouts.stream().filter(row -> row.identity().name().equals("Leaf"))
          .findFirst().orElseThrow(() -> refused("Leaf constructor row is missing")).tag();
    }
    List<FinishedModuleReplay.Op> prefix = List.of(
        new FinishedModuleReplay.LabelOp(method.name()),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.FieldOp(
            "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con"),
        new FinishedModuleReplay.FieldOp(
            "getfield", "ghcjvm.rts.Con", "info", "Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.FieldOp(
            "getfield", "ghcjvm.rts.Info", "tag", "I"),
        new FinishedModuleReplay.StoreOp("istore", 2),
        new FinishedModuleReplay.LoadOp("iload", 2),
        new FinishedModuleReplay.I2LOp());
    if (method.code().size() < 15 || !method.code().subList(0, 11).equals(prefix)) {
      throw refused("algebraic case does not open with the source tag-dispatch word run");
    }
    if (!(method.code().get(11) instanceof FinishedModuleReplay.LdcLongOp word)
        || (leafTag != null && word.value() != leafTag)
        || !(method.code().get(12) instanceof FinishedModuleReplay.LCmpOp)
        || !method.code().get(13).equals(new FinishedModuleReplay.IfEqOp("tree_alt0"))
        || !method.code().get(14).equals(new FinishedModuleReplay.GotoOp("tree_alt1"))) {
      throw refused("algebraic case does not dispatch the source constructor tag to its matching source alternatives");
    }
  }

  /**
   * Exact static call-word geometry of the resume return point: both
   * constructions charge the canonical 8-byte word run, and the final
   * charge is followed by the exact RP push run of the two fresh values.
   */
  private static void checkResumePushGeometry(FinishedModuleReplay.FinishedMethod method) {
    List<FinishedModuleReplay.Op> code = method.code();
    List<Integer> charges = callPositions(method, "chargeAfterSuccess");
    if (charges.size() != 2) {
      throw refused("algebraic resume does not charge exactly its two source constructions");
    }
    for (int at : charges) {
      if (at < 4 || at + 1 >= code.size()
          || !(code.get(at - 4) instanceof FinishedModuleReplay.InvokeOp size
              && size.name().equals("constructorSizeWords"))
          || !(code.get(at - 3) instanceof FinishedModuleReplay.I2LOp)
          || !(code.get(at - 2) instanceof FinishedModuleReplay.LdcLongOp words
              && words.value() == 8L)
          || !(code.get(at - 1) instanceof FinishedModuleReplay.LMulOp)) {
        throw refused("algebraic allocation charge does not follow the exact size-words/i2l/8/lmul word run");
      }
    }
    List<Integer> inits = new ArrayList<>();
    for (int i = 0; i < charges.getLast(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call && call.name().equals("<init>")) {
        inits.add(i);
      }
    }
    if (inits.size() < 2
        || inits.get(inits.size() - 2) + 1 >= code.size()
        || inits.get(inits.size() - 1) + 1 >= code.size()
        || !(code.get(inits.get(inits.size() - 2) + 1) instanceof FinishedModuleReplay.StoreOp first
            && first.op().equals("astore"))
        || !(code.get(inits.get(inits.size() - 1) + 1) instanceof FinishedModuleReplay.StoreOp second
            && second.op().equals("astore"))) {
      throw refused("algebraic branch-arm allocations do not publish their two pushed values");
    }
    int base = charges.getLast() + 1;
    List<FinishedModuleReplay.Op> push = List.of(
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.LoadOp("aload", first.slot()),
        new FinishedModuleReplay.InvokeOp(
            "invokevirtual", "ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokestatic",
            "ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.LoadOp("aload", second.slot()),
        new FinishedModuleReplay.InvokeOp(
            "invokevirtual", "ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokestatic",
            "ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"));
    if (base + 12 > code.size() || !code.subList(base, base + 12).equals(push)) {
      throw refused("algebraic resume RP push geometry disagrees with the source frame");
    }
  }

  private static List<String> prepend(String first, List<String> rest) {
    var labels = new java.util.ArrayList<String>();
    labels.add(first);
    labels.addAll(rest);
    return List.copyOf(labels);
  }

  private static void expectCalls(Map<CallKey, Integer> actual, Map<CallKey, Integer> expected) {
    if (!actual.equals(expected)) throw refused("algebraic method contains an unlisted or missing runtime call");
  }

  private static void expectNew(FinishedModuleReplay.FinishedMethod method, List<String> expected) {
    List<String> actual = method.code().stream()
        .filter(FinishedModuleReplay.NewOp.class::isInstance)
        .map(FinishedModuleReplay.NewOp.class::cast)
        .map(FinishedModuleReplay.NewOp::cls).toList();
    if (!actual.equals(expected)) throw refused("algebraic allocation sequence differs from source profile");
  }

  private static void checkCapturedThunkAllocations(
      FinishedModuleReplay.FinishedMethod method, List<Integer> labels) {
    List<Integer> allocations = new java.util.ArrayList<>();
    for (int i = 0; i < method.code().size(); i++) {
      if (method.code().get(i).equals(new FinishedModuleReplay.NewOp("ghcjvm.rts.Thunk"))) {
        allocations.add(i);
      }
    }
    if (allocations.size() != labels.size()) throw refused("algebraic private allocation count changed");
    List<Integer> wordCopies = callPositions(method, "captureWords");
    List<Integer> refCopies = callPositions(method, "captureRefs");
    if (wordCopies.size() != labels.size() || refCopies.size() != labels.size()) {
      throw refused("algebraic private allocation does not have one exact captured-array pair");
    }
    for (int n = 0; n < allocations.size(); n++) {
      int at = allocations.get(n);
      if (at + 8 >= method.code().size()
          || !method.code().get(at + 1).equals(new FinishedModuleReplay.DupOp())
          || !method.code().get(at + 2).equals(new FinishedModuleReplay.LoadOp("aload", 0))
          || !method.code().get(at + 3).equals(new FinishedModuleReplay.FieldOp(
              "getfield", method.owner(), "infos", "[Lghcjvm/rts/Info;"))
          || !method.code().get(at + 4).equals(new FinishedModuleReplay.LdcIntOp(labels.get(n)))
          || !method.code().get(at + 5).equals(new FinishedModuleReplay.ArrayOp("aaload"))
          || !(method.code().get(at + 6) instanceof FinishedModuleReplay.LoadOp words)
          || !words.op().equals("aload")
          || !(method.code().get(at + 7) instanceof FinishedModuleReplay.LoadOp capturedRefs)
          || !capturedRefs.op().equals("aload")
          || !method.code().get(at + 8).equals(new FinishedModuleReplay.InvokeOp("invokespecial",
              "ghcjvm.rts.Thunk", "<init>", "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"))) {
        throw refused("algebraic fresh thunk does not consume its exact local Info and capture arrays");
      }
      int wordsAt = wordCopies.get(n), refsAt = refCopies.get(n);
      if (!(method.code().get(wordsAt + 1) instanceof FinishedModuleReplay.StoreOp wordsStore)
          || !(method.code().get(refsAt + 1) instanceof FinishedModuleReplay.StoreOp refsStore)
          || wordsAt >= refsAt || refsAt >= at
          || !words.equals(new FinishedModuleReplay.LoadOp("aload", wordsStore.slot()))
          || !capturedRefs.equals(new FinishedModuleReplay.LoadOp("aload", refsStore.slot()))) {
        throw refused("algebraic fresh thunk does not consume the immediately preceding copied capture arrays");
      }
    }
  }

  private static void checkCaptureCopies(
      FinishedModuleReplay.FinishedMethod method, List<Integer> expectedRefCounts) {
    List<Integer> refs = callPositions(method, "captureRefs");
    List<Integer> words = callPositions(method, "captureWords");
    if (refs.size() != expectedRefCounts.size() || words.size() != expectedRefCounts.size()) {
      throw refused("algebraic private thunks do not have one capture copy pair each");
    }
    checkCaptureArray(method, words, "w", 0);
    for (int i = 0; i < refs.size(); i++) {
      checkCaptureArray(method, List.of(refs.get(i)), "r", expectedRefCounts.get(i));
    }
  }

  private static void checkCaptureArray(FinishedModuleReplay.FinishedMethod method,
      List<Integer> positions, String bank, int count) {
    for (int at : positions) {
      if (at < 3 || at + 1 >= method.code().size()
          || !method.code().get(at - 3).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          || !method.code().get(at - 2).equals(new FinishedModuleReplay.FieldOp(
              "getfield", "ghcjvm.rts.Fiber", bank, bank.equals("w") ? "[J" : "[Ljava/lang/Object;"))
          || !method.code().get(at - 1).equals(new FinishedModuleReplay.LdcIntOp(count))
          || !(method.code().get(at + 1) instanceof FinishedModuleReplay.StoreOp store)
          || !store.op().equals("astore")) {
        throw refused("algebraic capture copy does not take the exact reserved Fiber bank prefix");
      }
    }
  }

  private static List<Integer> callPositions(FinishedModuleReplay.FinishedMethod method,
      String name) {
    List<Integer> positions = new java.util.ArrayList<>();
    for (int i = 0; i < method.code().size(); i++) {
      if (method.code().get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.name().equals(name)) positions.add(i);
    }
    return List.copyOf(positions);
  }

  private static int invokeAt(FinishedModuleReplay.FinishedMethod method, String name) {
    for (int i = 0; i < method.code().size(); i++) {
      if (method.code().get(i) instanceof FinishedModuleReplay.InvokeOp call && call.name().equals(name)) return i;
    }
    return -1;
  }

  private static int nthInvokeAt(FinishedModuleReplay.FinishedMethod method, String name, int ordinal) {
    int seen = 0;
    for (int i = 0; i < method.code().size(); i++) {
      if (method.code().get(i) instanceof FinishedModuleReplay.InvokeOp call && call.name().equals(name)) {
        if (seen++ == ordinal) return i;
      }
    }
    return -1;
  }

  private static int labelPosition(FinishedModuleReplay.FinishedMethod method, String label) {
    for (int i = 0; i < method.code().size(); i++) {
      if (method.code().get(i).equals(new FinishedModuleReplay.LabelOp(label))) return i;
    }
    return -1;
  }

  /** The current algebraic profile is acyclic inside each Java method. */
  private static void checkForwardDispatch(FinishedModuleReplay.FinishedMethod method) {
    for (int i = 0; i < method.code().size(); i++) {
      FinishedModuleReplay.Op op = method.code().get(i);
      String target = op instanceof FinishedModuleReplay.GotoOp branch ? branch.target()
          : op instanceof FinishedModuleReplay.IfEqOp branch ? branch.target()
          : op instanceof FinishedModuleReplay.IfNeOp branch ? branch.target() : null;
      if (target == null) continue;
      int destination = labelPosition(method, target);
      if (destination <= i) throw refused("algebraic dispatch contains a missing/backward branch target");
    }
    long equals = method.code().stream().filter(FinishedModuleReplay.IfEqOp.class::isInstance).count();
    long notEquals = method.code().stream().filter(FinishedModuleReplay.IfNeOp.class::isInstance).count();
    long gotos = method.code().stream().filter(FinishedModuleReplay.GotoOp.class::isInstance).count();
    if (equals != 1 || notEquals != 1 || gotos != 1
        || !method.code().contains(new FinishedModuleReplay.IfEqOp("tree_alt0"))
        || !method.code().contains(new FinishedModuleReplay.GotoOp("tree_alt1"))) {
      throw refused("algebraic dispatch must select exactly the source Leaf and Branch arms");
    }
  }

  private static boolean hasReserve(List<FinishedModuleReplay.Op> code,
      int at, int words, int refs, String ready) {
    return at >= 3 && code.get(at - 3).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        && code.get(at - 2).equals(new FinishedModuleReplay.LdcIntOp(words))
        && code.get(at - 1).equals(new FinishedModuleReplay.LdcIntOp(refs))
        && code.get(at + 1).equals(new FinishedModuleReplay.IfNeOp(ready));
  }

  /** Requires exact sequential clearing of the selected Fiber reference prefix. */
  private static void checkClearRuns(FinishedModuleReplay.FinishedMethod method, int runCount) {
    int count = (int) method.code().stream().filter(op -> op instanceof FinishedModuleReplay.InvokeOp call
        && call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("takeR")).count();
    if (count != 64 * runCount) throw refused("algebraic method does not clear each semantic REF register exactly once per path");
    int cursor = 0;
    for (int run = 0; run < runCount; run++) {
      boolean found = false;
      for (; cursor + 255 < method.code().size(); cursor++) {
        if (!(method.code().get(cursor) instanceof FinishedModuleReplay.LoadOp load)
            || !load.equals(new FinishedModuleReplay.LoadOp("aload", 1))
            || !method.code().get(cursor + 1).equals(new FinishedModuleReplay.LdcIntOp(0))) continue;
        int scratch = -1;
        boolean matches = true;
        for (int i = 0; i < 64; i++) {
          int base = cursor + 4 * i;
          if (!method.code().get(base).equals(new FinishedModuleReplay.LoadOp("aload", 1))
              || !method.code().get(base + 1).equals(new FinishedModuleReplay.LdcIntOp(i))
              || !method.code().get(base + 2).equals(new FinishedModuleReplay.InvokeOp("invokevirtual",
                  "ghcjvm.rts.Fiber", "takeR", "(I)Ljava/lang/Object;"))
              || !(method.code().get(base + 3) instanceof FinishedModuleReplay.StoreOp store)
              || !store.op().equals("astore")) {
            matches = false;
            break;
          }
          if (scratch < 0) scratch = store.slot();
          if (store.slot() != scratch) { matches = false; break; }
        }
        if (matches) { cursor += 256; found = true; break; }
      }
      if (!found) throw refused("algebraic method REF-bank clear window is malformed");
    }
  }

  private static FinishedModuleReplay.FinishedRefused refused(String message) {
    return new FinishedModuleReplay.FinishedRefused(message);
  }
}
