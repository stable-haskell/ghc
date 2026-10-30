// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/** Pure parser, geometry, and Function Info join controls for local function metadata. */
public final class LocalFunctionInfoContextCheck {
  private LocalFunctionInfoContextCheck() {}

  private static int checks;

  public static void main(String[] args) {
    Map<String, Object> row = row(9, "ds", 0);
    List<LocalFunctionInfoContext> parsed = LocalFunctionInfoContext.parse(List.of(row));
    LocalFunctionInfoContext context = parsed.getFirst();
    check("source capture may map to no physical capture slots",
        context.sourceCaptures().size() == 1 && context.captureMap().getFirst().physical().isEmpty()
            && context.physicalCaptures().isEmpty());
    check("lifted formal/result and incoming reference geometry are preserved",
        context.formalArity() == 1 && context.formalReps().equals(List.of("lifted"))
            && context.resultReps().equals(List.of("lifted"))
            && context.incomingW() == 0 && context.incomingR() == 1);
    check("tagged local path is retained without inventing module/unit on local ids",
        context.path().equals(List.of(new LocalFunctionInfoContext.PathStep("let_body", null, null)))
            && context.id().name().equals("ds") && context.id().ord() == 0);
    Map<String, Object> mapped = row(10, "ds5", 1);
    mapped.put("capture_map", List.of(capture("ds5", 1, "w0", 2)));
    mapped.put("physical_captures", List.of(Map.of("id", local("w0", 2), "rep", "int")));
    mapped.put("incoming_w", 1);
    LocalFunctionInfoContext mappedContext = LocalFunctionInfoContext.parse(List.of(mapped)).getFirst();
    check("capture map preserves materialized integer slot order and bank counts",
        mappedContext.captureMap().getFirst().physical().equals(List.of(localKey("w0", 2)))
            && mappedContext.incomingW() == 1 && mappedContext.incomingR() == 1);
    refused("empty local_function_infos is omitted", List.of());
    Map<String, Object> mismatchedSource = copy(row);
    mismatchedSource.put("source_captures", List.of(local("ds5", 1)));
    refused("capture map source order must match source captures", List.of(mismatchedSource));

    Map<String, Object> unknown = copy(row);
    unknown.put("future", true);
    refused("unknown row key", List.of(unknown));
    Map<String, Object> missing = copy(row);
    missing.remove("incoming_r");
    refused("missing required row key", List.of(missing));
    Map<String, Object> nonLiftedFormal = copy(row);
    nonLiftedFormal.put("formal_reps", List.of("int"));
    refused("unsupported formal representation", List.of(nonLiftedFormal));
    Map<String, Object> wrongBank = copy(row);
    wrongBank.put("incoming_r", 2);
    refused("incoming bank count disagreement", List.of(wrongBank));
    Map<String, Object> wrongPath = copy(row);
    wrongPath.put("path", List.of(Map.of("kind", "let_body", "index", 0)));
    refused("tagged path exact keys", List.of(wrongPath));
    Map<String, Object> duplicatePhysical = copy(row);
    duplicatePhysical.put("physical_captures", List.of(
        physical("r0", 1), physical("r0", 1)));
    duplicatePhysical.put("incoming_r", 3);
    refused("duplicate physical capture identity", List.of(duplicatePhysical));
    Map<String, Object> foreignCapture = copy(row);
    foreignCapture.put("capture_map", List.of(capture("ds", 0, "foreign", 1)));
    refused("capture map cannot name an undeclared physical slot", List.of(foreignCapture));
    Map<String, Object> reorderedMap = copy(row);
    reorderedMap.put("source_captures", List.of(local("ds", 0), local("ds5", 1)));
    reorderedMap.put("capture_map", List.of(capture("ds", 0, "r1", 2), capture("ds5", 1, "r0", 3)));
    reorderedMap.put("physical_captures", List.of(physical("r0", 3), physical("r1", 2)));
    reorderedMap.put("incoming_r", 3);
    refused("physical capture slots follow stable first-use order", List.of(reorderedMap));
    Map<String, Object> duplicatePath = row(10, "ds5", 1);
    refused("duplicate owner/source path", List.of(row, duplicatePath));
    Map<String, Object> reverseLabels = row(10, "ds5", 1);
    reverseLabels.put("label", 8);
    reverseLabels.put("info_index", 8);
    reverseLabels.put("path", List.of(Map.of("kind", "tick_body")));
    refused("source-order labels are strictly increasing", List.of(row, reverseLabels));
    LocalFunctionInfoContext mixed =
        LocalFunctionInfoContext.parse(List.of(mixedBankRow(64, 63))).getFirst();
    check("mixed 127-slot capture geometry fits the per-bank limits",
        mixed.incomingW() == 64 && mixed.incomingR() == 64
            && mixed.physicalCaptures().size() == 127);
    refused("integer capture bank above 64 refuses", List.of(mixedBankRow(65, 0)));
    refused("lifted capture bank above 64 refuses", List.of(mixedBankRow(0, 65)));

    testMethodJoin(context);
    testSameOwnerGroup(context);
    testAfterLexicalInfo();
    testLexicalAnchors();
    testCompletePrivateFunctionMember();
    testThunkOwnerPositive();
    testLocalJoinRefusalMatrix();
    System.out.println("PASS " + checks + " local Function context and Info join checks");
  }

  private static void testMethodJoin(LocalFunctionInfoContext context) {
    FinishedModuleReplay.Binding owner = context.owner();
    FinishedModuleReplay.FinishedMethod entry = method(owner, 8, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1);
    FinishedModuleReplay.FinishedMethod local = method(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1);
    Set<Integer> positions = LocalFunctionFinishedChecks.validate(List.of(entry, local),
        List.of(context), List.of());
    check("local Function row joins one same-owner b9 Function Info", positions.equals(Set.of(1)));

    refusesJoin("Info arity mismatch", List.of(entry,
        method(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 2, 0, 1)), context);
    refusesJoin("wrong physical Info kind", List.of(entry,
        method(owner, 9, FinishedModuleReplay.InfoKind.THUNK, 1, 0, 1)), context);
    refusesJoin("duplicate module Info label", List.of(entry,
        method(owner, 8, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1), local), context);
    refusesJoin("label gap after public entry", List.of(entry,
        method(owner, 10, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1)), context);
    refusesJoin("missing local Function method", List.of(entry), context);
    FinishedModuleReplay.Binding foreign = new FinishedModuleReplay.Binding(
        "binding", "main", "Main", "other", "v", null, null);
    refusesJoin("foreign local Function method binding", List.of(entry,
        method(foreign, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1)), context);
    refusesJoin("counterfeit second public Function entry", List.of(entry, local,
        method(owner, 10, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1)), context);
    checks++;
    try {
      ModuleCodeWriter.buildCollection(new ModuleCodeWriter.ModuleSpec("hs.main.Main",
          List.of(entry, local), List.of(owner, owner), List.of(), List.of(), List.of(), 8, "Main"));
      throw new AssertionError("accepted extra same-owner Function method without local_function_infos");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // The ordinary binding-group gate must not silently accept a missing local-context row.
    }
  }

  private static void testSameOwnerGroup(LocalFunctionInfoContext first) {
    Map<String, Object> secondRow = row(10, "ds5", 1);
    secondRow.put("path", List.of(Map.of("kind", "tick_body")));
    LocalFunctionInfoContext second =
        LocalFunctionInfoContext.parse(List.of(secondRow)).getFirst();
    FinishedModuleReplay.Binding owner = first.owner();
    FinishedModuleReplay.FinishedMethod entry =
        method(owner, 8, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1);
    FinishedModuleReplay.FinishedMethod firstLocal =
        method(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1);
    FinishedModuleReplay.FinishedMethod secondLocal =
        method(owner, 10, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1);
    List<FinishedModuleReplay.FinishedMethod> methods =
        List.of(entry, firstLocal, secondLocal);
    check("two same-owner local rows join dense labels after the public entry",
        LocalFunctionFinishedChecks.validate(methods, List.of(first, second), List.of())
            .equals(Set.of(1, 2)));
    checks++;
    // Actual source profile: the owning public carrier is a THUNK0 entry
    // (cgrun008-style lexical owners), while local rows stay FUNCTION.
    FinishedModuleReplay.FinishedMethod thunkEntry =
        method(owner, 8, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0);
    check("same-owner local rows join under a public THUNK0 entry",
        LocalFunctionFinishedChecks.validate(
                List.of(thunkEntry, firstLocal, secondLocal), List.of(first, second), List.of())
            .equals(Set.of(1, 2)));
    checks++;
    try {
      ModuleCodeWriter.buildCollection(new ModuleCodeWriter.ModuleSpec("hs.main.Main",
          methods, List.of(owner, owner, owner), List.of(), List.of(), List.of(), 8, "Main",
          List.of(), List.of(), List.of(), List.of(), List.of(), List.of(),
          List.of(first, second)));
      // Narrow exclusion accepted: duplicate owner only at validated local positions.
    } catch (FinishedModuleReplay.FinishedRefused e) {
      throw new AssertionError("refused same-owner local group in the collection writer: "
          + e.getMessage());
    }
    checks++;
    try {
      ModuleCodeWriter.buildCollection(new ModuleCodeWriter.ModuleSpec("hs.main.Main",
          methods, List.of(owner, owner, owner), List.of(), List.of(), List.of(), 8, "Main"));
      throw new AssertionError("accepted same-owner group without local_function_infos");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Without the validated contexts the duplicate owner must still refuse.
    }
  }

  /** Mixed capture banks: {@code ints} INT plus {@code refs} LIFTED physical slots. */
  private static Map<String, Object> mixedBankRow(int ints, int refs) {
    Map<String, Object> base = row(9, "ds", 0);
    List<Object> sources = new ArrayList<>();
    List<Object> mappings = new ArrayList<>();
    List<Object> physical = new ArrayList<>();
    for (int i = 0; i < ints; i++) {
      Map<String, Object> local = local("w" + i, i);
      sources.add(local);
      mappings.add(Map.of("source", local, "physical", List.of(local)));
      physical.add(Map.of("id", local, "rep", "int"));
    }
    for (int i = 0; i < refs; i++) {
      Map<String, Object> local = local("r" + i, ints + i);
      sources.add(local);
      mappings.add(Map.of("source", local, "physical", List.of(local)));
      physical.add(Map.of("id", local, "rep", "lifted"));
    }
    base.put("source_captures", sources);
    base.put("capture_map", mappings);
    base.put("physical_captures", physical);
    base.put("incoming_w", ints);
    base.put("incoming_r", 1 + refs);
    return base;
  }

  private static void testAfterLexicalInfo() {
    Map<String, Object> shiftedRow = row(10, "ds", 0);
    LocalFunctionInfoContext local = LocalFunctionInfoContext.parse(List.of(shiftedRow)).getFirst();
    FinishedModuleReplay.Binding owner = local.owner();
    PrivateInfoContext.LocalKey localThunk = new PrivateInfoContext.LocalKey(
        "binding", "v", "outerThunk", 2, null);
    LexicalInfoContext lexical = new LexicalInfoContext(owner, List.of(0), 9, 9,
        new LexicalInfoContext.Thunk(localThunk, 0, List.of()), null);
    List<FinishedModuleReplay.FinishedMethod> methods = List.of(
        method(owner, 8, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1),
        method(owner, 9, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0),
        method(owner, 10, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1));
    check("local Function labels follow the existing lexical Info range",
        LocalFunctionFinishedChecks.validate(methods, List.of(local), List.of(lexical)).equals(Set.of(2)));
  }

  private static void refusesJoin(String name, List<FinishedModuleReplay.FinishedMethod> methods,
      LocalFunctionInfoContext context) {
    checks++;
    try {
      LocalFunctionFinishedChecks.validate(methods, List.of(context), List.of());
      throw new AssertionError("accepted " + name);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Expected refusal at the source-to-Info join.
    }
    checks++;
    try {
      LexicalInfoContext.publicEntryIndices(List.of(), methods, List.of(context));
      throw new AssertionError("entry discovery accepted " + name);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Entry discovery must validate the declaration before hiding a method.
    }
  }

  private static void testLexicalAnchors() {
    LocalFunctionInfoContext fn =
        LocalFunctionInfoContext.parse(List.of(row(9, "ds", 0))).getFirst();
    FinishedModuleReplay.Binding owner = fn.owner();
    PrivateInfoContext.LocalKey anchor = localKey("ds", 0);
    PrivateInfoContext.LocalKey thunkLocal = localKey("t", 9);
    LexicalInfoContext anchoredThunk = new LexicalInfoContext(owner, List.of(0), 10, 10,
        new LexicalInfoContext.Thunk(thunkLocal, 0, List.of()), anchor);
    LexicalInfoContext anchoredResume = new LexicalInfoContext(owner, List.of(0, 0, 1), 11, 11,
        new LexicalInfoContext.Resume(10, List.of(LexicalInfoContext.Rep.LIFTED), List.of()),
        anchor);
    List<FinishedModuleReplay.FinishedMethod> methods = List.of(
        method(owner, 8, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1),
        method(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1),
        method(owner, 10, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0),
        method(owner, 11, FinishedModuleReplay.InfoKind.RETURN_POINT, 1, 0, 1));
    check("anchored lexical rows join the same-owner local function",
        LocalFunctionFinishedChecks.validate(methods, List.of(fn),
            List.of(anchoredThunk, anchoredResume)).equals(Set.of(1)));
    LexicalInfoContext foreignAnchor = new LexicalInfoContext(owner, List.of(0, 0, 1), 11, 11,
        new LexicalInfoContext.Resume(10, List.of(LexicalInfoContext.Rep.LIFTED), List.of()),
        new PrivateInfoContext.LocalKey("binding", "v", "unknown", 7, null));
    refusesAnchoredJoin("lexical anchor outside the owner's local functions", methods,
        List.of(fn), List.of(anchoredThunk, foreignAnchor));
    LexicalInfoContext foreignEntry = new LexicalInfoContext(owner, List.of(0, 0, 1), 11, 11,
        new LexicalInfoContext.Resume(8, List.of(LexicalInfoContext.Rep.LIFTED), List.of()),
        anchor);
    refusesAnchoredJoin("anchored resume with a foreign entry", methods,
        List.of(fn), List.of(anchoredThunk, foreignEntry));
  }

  /**
   * Complete private FUNCTION member case: one same-owner b9 FUNCTION member
   * sits contiguously after the public b8 entry, and anchored member thunk
   * plus resume geometry resolves to that member's label.
   */
  private static void testCompletePrivateFunctionMember() {
    LocalFunctionInfoContext fn =
        LocalFunctionInfoContext.parse(List.of(row(9, "ds", 0))).getFirst();
    FinishedModuleReplay.Binding owner = fn.owner();
    check("complete member is a private FUNCTION label contiguous after its public owner",
        fn.label() == 9 && fn.infoIndex() == 9
            && fn.formalReps().equals(List.of("lifted"))
            && fn.resultReps().equals(List.of("lifted"))
            && fn.incomingW() == 0 && fn.incomingR() == 1);
    PrivateInfoContext.LocalKey anchor = localKey("ds", 0);
    PrivateInfoContext.LocalKey thunkLocal = localKey("t", 9);
    LexicalInfoContext memberThunk = new LexicalInfoContext(owner, List.of(0), 10, 10,
        new LexicalInfoContext.Thunk(thunkLocal, 0, List.of()), anchor);
    LexicalInfoContext memberResume = new LexicalInfoContext(owner, List.of(0, 0, 1), 11, 11,
        new LexicalInfoContext.Resume(10, List.of(LexicalInfoContext.Rep.LIFTED), List.of()),
        anchor);
    List<FinishedModuleReplay.FinishedMethod> methods = List.of(
        method(owner, 8, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1),
        method(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1),
        method(owner, 10, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0),
        method(owner, 11, FinishedModuleReplay.InfoKind.RETURN_POINT, 1, 0, 1));
    check("complete private FUNCTION member joins contiguously with member resume geometry",
        LocalFunctionFinishedChecks.validate(methods, List.of(fn),
            List.of(memberThunk, memberResume)).equals(Set.of(1)));
    check("entry discovery excludes only the validated private member",
        LexicalInfoContext.publicEntryIndices(List.of(memberThunk, memberResume),
            methods, List.of(fn)).get(owner) == 8);
  }

  /** Positive THUNK case: local FUNCTION rows join under a public THUNK0 owner entry. */
  private static void testThunkOwnerPositive() {
    LocalFunctionInfoContext first =
        LocalFunctionInfoContext.parse(List.of(row(9, "ds", 0))).getFirst();
    Map<String, Object> secondRow = row(10, "ds5", 1);
    secondRow.put("path", List.of(Map.of("kind", "tick_body")));
    LocalFunctionInfoContext second =
        LocalFunctionInfoContext.parse(List.of(secondRow)).getFirst();
    FinishedModuleReplay.Binding owner = first.owner();
    FinishedModuleReplay.FinishedMethod thunkEntry =
        method(owner, 8, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0);
    FinishedModuleReplay.FinishedMethod firstLocal =
        method(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1);
    FinishedModuleReplay.FinishedMethod secondLocal =
        method(owner, 10, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1);
    check("local FUNCTION members join under a public THUNK0 owner entry",
        LocalFunctionFinishedChecks.validate(
                List.of(thunkEntry, firstLocal, secondLocal),
                List.of(first, second), List.of())
            .equals(Set.of(1, 2)));
  }

  /** Join refusal matrix: wrong-owner, wrong-kind, missing, duplicate, ambiguous, counterfeit. */
  private static void testLocalJoinRefusalMatrix() {
    LocalFunctionInfoContext context =
        LocalFunctionInfoContext.parse(List.of(row(9, "ds", 0))).getFirst();
    FinishedModuleReplay.Binding owner = context.owner();
    FinishedModuleReplay.FinishedMethod entry =
        method(owner, 8, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1);
    FinishedModuleReplay.FinishedMethod local =
        method(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1);
    FinishedModuleReplay.Binding foreign = new FinishedModuleReplay.Binding(
        "binding", "main", "Main", "other", "v", null, null);
    refusesJoin("wrong-owner local member binding", List.of(entry,
        method(foreign, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1)), context);
    refusesJoin("wrong-kind local member (THUNK0 physical kind)", List.of(entry,
        method(owner, 9, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0)), context);
    refusesJoin("wrong-kind local member (RETURN_POINT physical kind)", List.of(entry,
        method(owner, 9, FinishedModuleReplay.InfoKind.RETURN_POINT, 1, 0, 1)), context);
    refusesJoin("missing local member method", List.of(entry), context);
    refusesJoin("duplicate local member Info index", List.of(entry, local,
        method(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1)), context);
    // A second same-placement b9 member refuses at the duplicate-index gate
    // before the ambiguity gate; either way the ambiguous placement refuses.
    refusesJoin("ambiguous duplicate local member placement", List.of(entry, local,
        method(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1)), context);
    refusesJoin("counterfeit second public entry without a local row", List.of(entry, local,
        method(owner, 10, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1)), context);
  }

  private static void refusesAnchoredJoin(String name,
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<LocalFunctionInfoContext> functions, List<LexicalInfoContext> lexical) {
    checks++;
    try {
      LocalFunctionFinishedChecks.validate(methods, functions, lexical);
      throw new AssertionError("accepted " + name);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Expected refusal at the anchor-to-function join.
    }
  }

  private static FinishedModuleReplay.FinishedMethod method(FinishedModuleReplay.Binding owner,
      int label, FinishedModuleReplay.InfoKind kind, int arity, int incomingW, int incomingR) {
    FinishedModuleReplay.MethodInfo info = new FinishedModuleReplay.MethodInfo(label, kind,
        "b" + label, arity, incomingW, incomingR, 0, 0, false);
    // Fixture provenance must satisfy the production provenance gates in
    // FinishedModuleReplay.verify (64 lowercase hex doc/source hashes,
    // max_locals >= receiver+fiber): same "0"/"1"-repeat convention as the
    // AlgebraicInfoContextCheck synthetic methods. Production checks unchanged.
    return new FinishedModuleReplay.FinishedMethod(owner, "hs/main/Main", "b" + label,
        "(Lghcjvm/rts/Fiber;)I", "0".repeat(64), "1".repeat(64), 2, List.of(info), List.of(
            new FinishedModuleReplay.LabelOp("b" + label), new FinishedModuleReplay.LdcIntOp(0),
            new FinishedModuleReplay.IReturnOp()));
  }

  private static Map<String, Object> row(int label, String local, int ord) {
    Map<String, Object> localId = local(local, ord);
    return new HashMap<>(Map.ofEntries(
        Map.entry("owner", Map.of("entity", "binding", "unit", "main", "module", "Main",
            "name", "main_sat", "ns", "v")),
        Map.entry("id", localId),
        Map.entry("path", List.of(Map.of("kind", "let_body"))),
        Map.entry("label", label), Map.entry("info_index", label),
        Map.entry("formal_arity", 1), Map.entry("formal_reps", List.of("lifted")),
        Map.entry("result_reps", List.of("lifted")), Map.entry("source_captures", List.of(localId)),
        Map.entry("capture_map", List.of(Map.of("source", localId, "physical", List.of()))),
        Map.entry("physical_captures", List.of()), Map.entry("incoming_w", 0),
        Map.entry("incoming_r", 1)));
  }

  private static Map<String, Object> local(String name, int ord) {
    return Map.of("entity", "binding", "name", name, "ns", "v", "ord", ord);
  }

  private static PrivateInfoContext.LocalKey localKey(String name, int ord) {
    return new PrivateInfoContext.LocalKey("binding", "v", name, ord, null);
  }

  private static Map<String, Object> physical(String name, int ord) {
    return Map.of("id", local(name, ord), "rep", "lifted");
  }

  private static Map<String, Object> capture(String source, int sourceOrd,
      String physical, int physicalOrd) {
    return Map.of("source", local(source, sourceOrd),
        "physical", List.of(local(physical, physicalOrd)));
  }

  private static Map<String, Object> copy(Map<String, Object> row) {
    return new HashMap<>(row);
  }

  private static void refused(String name, Object rows) {
    checks++;
    try {
      LocalFunctionInfoContext.parse(rows);
      throw new AssertionError("accepted " + name);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Expected strict parser refusal.
    }
  }

  private static void check(String name, boolean condition) {
    checks++;
    if (!condition) throw new AssertionError(name);
  }
}
