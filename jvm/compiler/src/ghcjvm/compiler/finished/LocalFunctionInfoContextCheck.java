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
    testMemberResumeDispatch();
    testMemberResumeDispatchRefusals();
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

  /**
   * Positive actual008-shaped member resume: the b10 RETURN_POINT resume carries the
   * owner's declared ds/0 function id with entry 9, restores the incoming plus one
   * saved REF, then takes the exact Fiber.r[0]/Con/info/tag window against known tag 1
   * with one ifeq plus one goto over two straight ireturn arms (the second closes an
   * admitted Apply tail transfer). The whole module joins source contexts and locals.
   */
  private static void testMemberResumeDispatch() {
    MemberResumeFixture base = memberResumeFixture();
    LexicalFinishedChecks.verifyModule(base.methods(), List.of(base.resume()), List.of(),
        base.layouts(), List.of(base.fn()));
    check("actual008-shaped member resume keeps b8 as its one public entry",
        LexicalInfoContext.publicEntryIndices(
            List.of(base.resume()), base.methods(), List.of(base.fn()))
            .get(base.fn().owner()) == 8);
  }

  private record MemberResumeFixture(LocalFunctionInfoContext fn, LexicalInfoContext resume,
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<ConstructorLayoutContext> layouts) {}

  private static MemberResumeFixture memberResumeFixture() {
    LocalFunctionInfoContext fn =
        LocalFunctionInfoContext.parse(List.of(row(9, "ds", 0))).getFirst();
    FinishedModuleReplay.Binding owner = fn.owner();
    LexicalInfoContext resume = new LexicalInfoContext(owner, List.of(0, 0, 1), 10, 10,
        new LexicalInfoContext.Resume(9, List.of(LexicalInfoContext.Rep.LIFTED),
            List.of(new LexicalInfoContext.Slot(localKey("r0", 3),
                LexicalInfoContext.Rep.LIFTED))),
        localKey("ds", 0));
    ConstructorLayoutContext layout = new ConstructorLayoutContext(
        new FinishedModuleReplay.Binding("constructor", "main", "Main", "Con1", "d", null, null),
        1, List.of());
    List<FinishedModuleReplay.FinishedMethod> methods = List.of(
        straightOwnerMethod(owner, 8, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1),
        straightOwnerMethod(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1),
        memberResumeMethod(owner, resume, 1, "arm0", "arm1", 3));
    return new MemberResumeFixture(fn, resume, methods, List.of(layout));
  }

  private static FinishedModuleReplay.FinishedMethod straightOwnerMethod(
      FinishedModuleReplay.Binding owner, int label, FinishedModuleReplay.InfoKind kind,
      int arity, int incomingW, int incomingR) {
    String reserve = kind == FinishedModuleReplay.InfoKind.RETURN_POINT
        ? "reserveCurrentSegment" : "reserve";
    String name = "b" + label;
    String ready = name + "ready";
    FinishedModuleReplay.MethodInfo info = new FinishedModuleReplay.MethodInfo(label, kind, name,
        arity, incomingW, incomingR, 0, 0, false);
    return finishedMethod(owner, name, 2, info, List.of(
        new FinishedModuleReplay.LabelOp(name),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber", reserve, "(II)Z"),
        new FinishedModuleReplay.IfNeOp(ready),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserveFailed", "()I"),
        new FinishedModuleReplay.IReturnOp(),
        new FinishedModuleReplay.LabelOp(ready),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.IReturnOp()));
  }

  private static FinishedModuleReplay.FinishedMethod finishedMethod(
      FinishedModuleReplay.Binding owner, String name, int maxLocals,
      FinishedModuleReplay.MethodInfo info, List<FinishedModuleReplay.Op> code) {
    return new FinishedModuleReplay.FinishedMethod(owner, "hs/main/Main", name,
        "(Lghcjvm/rts/Fiber;)I", "0".repeat(64), "1".repeat(64), maxLocals, List.of(info), code);
  }

  private static FinishedModuleReplay.FinishedMethod memberResumeMethod(
      FinishedModuleReplay.Binding owner, LexicalInfoContext resume, long tag,
      String leaf, String branch, int tagSlot) {
    return memberResumeMethod(owner, resume, tag, leaf, branch, tagSlot, List.of(2), List.of(),
        dispatchFirstArm(), dispatchSecondArm());
  }

  private static List<FinishedModuleReplay.Op> dispatchFirstArm() {
    return new ArrayList<>(List.of(
        new FinishedModuleReplay.LdcIntOp(0), new FinishedModuleReplay.IReturnOp()));
  }

  private static List<FinishedModuleReplay.Op> dispatchSecondArm() {
    return new ArrayList<>(List.of(applyVoidTail(), new FinishedModuleReplay.IReturnOp()));
  }

  private static FinishedModuleReplay.InvokeOp applyVoidTail() {
    return new FinishedModuleReplay.InvokeOp("invokestatic", "ghcjvm.rts.Apply", "applyVoid",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I");
  }

  private static FinishedModuleReplay.FinishedMethod memberResumeMethod(
      FinishedModuleReplay.Binding owner, LexicalInfoContext resume, long tag,
      String leaf, String branch, int tagSlot,
      List<Integer> refSlots, List<Integer> wordSlots,
      List<FinishedModuleReplay.Op> firstArm, List<FinishedModuleReplay.Op> secondArm) {
    LexicalInfoContext.Resume shape = (LexicalInfoContext.Resume) resume.role();
    String name = "b" + resume.label();
    String ready = name + "ready";
    List<FinishedModuleReplay.Op> code = new ArrayList<>(List.of(
        new FinishedModuleReplay.LabelOp(name),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserveCurrentSegment", "(II)Z"),
        new FinishedModuleReplay.IfNeOp(ready),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserveFailed", "()I"),
        new FinishedModuleReplay.IReturnOp(),
        new FinishedModuleReplay.LabelOp(ready),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "popR", "()Ljava/lang/Object;"),
        new FinishedModuleReplay.PopOp()));
    for (int slot : refSlots) {
      code.add(new FinishedModuleReplay.LoadOp("aload", 1));
      code.add(new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
          "popR", "()Ljava/lang/Object;"));
      code.add(new FinishedModuleReplay.StoreOp("astore", slot));
    }
    for (int slot : wordSlots) {
      code.add(new FinishedModuleReplay.LoadOp("aload", 1));
      code.add(new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
          "popW", "()J"));
      code.add(new FinishedModuleReplay.StoreOp("lstore", slot));
    }
    code.add(new FinishedModuleReplay.LoadOp("aload", 1));
    code.add(new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Fiber", "r",
        "[Ljava/lang/Object;"));
    code.add(new FinishedModuleReplay.LdcIntOp(0));
    code.add(new FinishedModuleReplay.ArrayOp("aaload"));
    code.add(new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con"));
    code.add(new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Con", "info",
        "Lghcjvm/rts/Info;"));
    code.add(new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Info", "tag", "I"));
    code.add(new FinishedModuleReplay.StoreOp("istore", tagSlot));
    code.add(new FinishedModuleReplay.LoadOp("iload", tagSlot));
    code.add(new FinishedModuleReplay.I2LOp());
    code.add(new FinishedModuleReplay.LdcLongOp(tag));
    code.add(new FinishedModuleReplay.LCmpOp());
    code.add(new FinishedModuleReplay.IfEqOp(leaf));
    code.add(new FinishedModuleReplay.GotoOp(branch));
    code.add(new FinishedModuleReplay.LabelOp(leaf));
    code.addAll(firstArm);
    code.add(new FinishedModuleReplay.LabelOp(branch));
    code.addAll(secondArm);
    FinishedModuleReplay.MethodInfo info = new FinishedModuleReplay.MethodInfo(resume.label(),
        FinishedModuleReplay.InfoKind.RETURN_POINT, name, 1, 0, 1,
        shape.savedWords(), shape.savedRefs(), false);
    return finishedMethod(owner, name, 6, info, code);
  }

  /** Member-dispatch refusal matrix: every misshapen resume or frame refuses. */
  private static void testMemberResumeDispatchRefusals() {
    MemberResumeFixture base = memberResumeFixture();
    FinishedModuleReplay.Binding owner = base.fn().owner();
    // Unanchored branched resume keeps the straight frame rule.
    LexicalInfoContext unanchored = new LexicalInfoContext(owner, List.of(0, 0, 1), 9, 9,
        new LexicalInfoContext.Resume(8, List.of(LexicalInfoContext.Rep.LIFTED),
            List.of(new LexicalInfoContext.Slot(localKey("r0", 3),
                LexicalInfoContext.Rep.LIFTED))),
        null);
    refusesMemberModule("unanchored branched resume",
        List.of(straightOwnerMethod(owner, 8, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1),
            memberResumeMethod(owner, unanchored, 1, "arm0", "arm1", 3)),
        List.of(unanchored), base.layouts(), List.of());
    // Resume naming an unknown local refuses at the anchor join.
    refusesMemberModule("wrong parent id",
        base.methods(), List.of(resumeWithFunction(owner, base.resume(), localKey("other", 5))),
        base.layouts(), List.of(base.fn()));
    // Foreign-owned resume never joins the module methods.
    FinishedModuleReplay.Binding foreign = new FinishedModuleReplay.Binding(
        "binding", "main", "Main", "other", "v", null, null);
    refusesMemberModule("wrong owner",
        base.methods(), List.of(resumeWithOwner(base.resume(), foreign)),
        base.layouts(), List.of(base.fn()));
    // Entry naming the public entry instead of the declared member refuses.
    refusesMemberModule("entry naming a non-local row",
        base.methods(), List.of(resumeWithEntry(base.resume(), 8)),
        base.layouts(), List.of(base.fn()));
    // Unknown constructor tag breaks the exact tag window.
    refusesMemberModule("unknown constructor tag",
        replaceAt(base.methods(), 2, withCode(base.methods().get(2),
            withTag(base.methods().get(2).code(), 99))),
        List.of(base.resume()), base.layouts(), List.of(base.fn()));
    // A second conditional breaks the one-ifeq dispatch budget.
    refusesMemberModule("extra ifeq",
        replaceAt(base.methods(), 2, memberResumeMethod(owner, base.resume(), 1,
            "arm0", "arm1", 3, List.of(2), List.of(),
            new ArrayList<>(List.of(new FinishedModuleReplay.LdcIntOp(0),
                new FinishedModuleReplay.IfEqOp("arm0"),
                new FinishedModuleReplay.IReturnOp())),
            dispatchSecondArm())),
        List.of(base.resume()), base.layouts(), List.of(base.fn()));
    // A second goto breaks the one-goto dispatch budget.
    refusesMemberModule("backedge goto",
        replaceAt(base.methods(), 2, memberResumeMethod(owner, base.resume(), 1,
            "arm0", "arm1", 3, List.of(2), List.of(), dispatchFirstArm(),
            new ArrayList<>(List.of(applyVoidTail(),
                new FinishedModuleReplay.GotoOp("arm0"),
                new FinishedModuleReplay.IReturnOp())))),
        List.of(base.resume()), base.layouts(), List.of(base.fn()));
    // A third arm label breaks the two-arm dispatch shape.
    refusesMemberModule("extra label",
        replaceAt(base.methods(), 2, memberResumeMethod(owner, base.resume(), 1,
            "arm0", "arm1", 3, List.of(2), List.of(),
            new ArrayList<>(List.of(new FinishedModuleReplay.LdcIntOp(0),
                new FinishedModuleReplay.LabelOp("spare"),
                new FinishedModuleReplay.IReturnOp())),
            dispatchSecondArm())),
        List.of(base.resume()), base.layouts(), List.of(base.fn()));
    testMemberResumeTailRefusals(base, owner);
    testThunkAnchoredRefusal(base, owner);
  }

  private static void testMemberResumeTailRefusals(
      MemberResumeFixture base, FinishedModuleReplay.Binding owner) {
    // A nonterminal first arm breaks the per-arm terminal status with 3 ireturns intact.
    refusesMemberModule("nonterminal first arm with 3 total ireturns",
        replaceAt(base.methods(), 2, memberResumeMethod(owner, base.resume(), 1,
            "arm0", "arm1", 3, List.of(2), List.of(),
            new ArrayList<>(List.of(new FinishedModuleReplay.LdcIntOp(0),
                new FinishedModuleReplay.IReturnOp(), new FinishedModuleReplay.LdcIntOp(1))),
            dispatchSecondArm())),
        List.of(base.resume()), base.layouts(), List.of(base.fn()));
    // Reserve operands must equal the complete push budget.
    List<FinishedModuleReplay.Op> badReserve = new ArrayList<>(base.methods().get(2).code());
    badReserve.set(2, new FinishedModuleReplay.LdcIntOp(1));
    refusesMemberModule("reserve-operand counterfeit",
        replaceAt(base.methods(), 2, withCode(base.methods().get(2), badReserve)),
        List.of(base.resume()), base.layouts(), List.of(base.fn()));
    // A stray pop triple breaks the saved-bank pop counts.
    refusesMemberModule("pop-count counterfeit",
        replaceAt(base.methods(), 2, memberResumeMethod(owner, base.resume(), 1,
            "arm0", "arm1", 3, List.of(2), List.of(),
            new ArrayList<>(List.of(new FinishedModuleReplay.LoadOp("aload", 1),
                new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
                    "popR", "()Ljava/lang/Object;"),
                new FinishedModuleReplay.PopOp(),
                new FinishedModuleReplay.LdcIntOp(0),
                new FinishedModuleReplay.IReturnOp())),
            dispatchSecondArm())),
        List.of(base.resume()), base.layouts(), List.of(base.fn()));
    // A saved word reusing the saved REF slot breaks the lane overlap gate.
    LexicalInfoContext overlapResume = new LexicalInfoContext(owner, List.of(0, 0, 1), 10, 10,
        new LexicalInfoContext.Resume(9, List.of(LexicalInfoContext.Rep.LIFTED),
            List.of(new LexicalInfoContext.Slot(localKey("r0", 3),
                    LexicalInfoContext.Rep.LIFTED),
                new LexicalInfoContext.Slot(localKey("w0", 4),
                    LexicalInfoContext.Rep.INT))),
        localKey("ds", 0));
    refusesMemberModule("saved-slot overlap",
        List.of(base.methods().get(0), base.methods().get(1),
            memberResumeMethod(owner, overlapResume, 1, "arm0", "arm1", 3,
                List.of(2), List.of(2), dispatchFirstArm(), dispatchSecondArm())),
        List.of(overlapResume), base.layouts(), List.of(base.fn()));
  }

  private static LexicalInfoContext resumeWithFunction(
      FinishedModuleReplay.Binding owner, LexicalInfoContext resume,
      PrivateInfoContext.LocalKey functionId) {
    return new LexicalInfoContext(owner, resume.path(), resume.label(), resume.infoIndex(),
        resume.role(), functionId);
  }

  private static LexicalInfoContext resumeWithOwner(
      LexicalInfoContext resume, FinishedModuleReplay.Binding owner) {
    return new LexicalInfoContext(owner, resume.path(), resume.label(), resume.infoIndex(),
        resume.role(), resume.functionId());
  }

  private static LexicalInfoContext resumeWithEntry(LexicalInfoContext resume, int entryLabel) {
    LexicalInfoContext.Resume shape = (LexicalInfoContext.Resume) resume.role();
    return new LexicalInfoContext(resume.owner(), resume.path(), resume.label(),
        resume.infoIndex(),
        new LexicalInfoContext.Resume(entryLabel, shape.incoming(), shape.saved()),
        resume.functionId());
  }

  private static List<FinishedModuleReplay.FinishedMethod> replaceAt(
      List<FinishedModuleReplay.FinishedMethod> methods, int at,
      FinishedModuleReplay.FinishedMethod replacement) {
    List<FinishedModuleReplay.FinishedMethod> out = new ArrayList<>(methods);
    out.set(at, replacement);
    return List.copyOf(out);
  }

  private static FinishedModuleReplay.FinishedMethod withCode(
      FinishedModuleReplay.FinishedMethod method, List<FinishedModuleReplay.Op> code) {
    return new FinishedModuleReplay.FinishedMethod(method.binding(), method.owner(),
        method.name(), method.descriptor(), method.docHash(), method.srcHash(),
        method.maxLocals(), method.infos(), code);
  }

  private static List<FinishedModuleReplay.Op> withTag(
      List<FinishedModuleReplay.Op> code, long tag) {
    List<FinishedModuleReplay.Op> out = new ArrayList<>(code);
    for (int i = 0; i < out.size(); i++) {
      if (out.get(i) instanceof FinishedModuleReplay.LdcLongOp) {
        out.set(i, new FinishedModuleReplay.LdcLongOp(tag));
      }
    }
    return List.copyOf(out);
  }

  private static void refusesMemberModule(String name,
      List<FinishedModuleReplay.FinishedMethod> methods, List<LexicalInfoContext> contexts,
      List<ConstructorLayoutContext> layouts, List<LocalFunctionInfoContext> locals) {
    checks++;
    try {
      LexicalFinishedChecks.verifyModule(methods, contexts, List.of(), layouts, locals);
      throw new AssertionError("accepted " + name);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // The member-dispatch frame profile must refuse here.
    }
  }

  /**
   * THUNK-anchored branched resume keeps the straight rule: the entry names the member
   * thunk rather than the declared private FUNCTION, so no dispatch applies. The entry
   * body carries the thunk's one exact captured-array allocation site.
   */
  private static void testThunkAnchoredRefusal(
      MemberResumeFixture base, FinishedModuleReplay.Binding owner) {
    LexicalInfoContext memberThunk = new LexicalInfoContext(owner, List.of(0), 10, 10,
        new LexicalInfoContext.Thunk(localKey("t", 9), 0, List.of()), localKey("ds", 0));
    LexicalInfoContext thunkAnchored = new LexicalInfoContext(owner, List.of(0, 0, 1), 11, 11,
        new LexicalInfoContext.Resume(10, List.of(LexicalInfoContext.Rep.LIFTED),
            List.of(new LexicalInfoContext.Slot(localKey("r0", 3),
                LexicalInfoContext.Rep.LIFTED))),
        localKey("ds", 0));
    refusesMemberModule("THUNK-anchored branched resume",
        List.of(entryWithThunkAllocation(owner, 10),
            straightOwnerMethod(owner, 9, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1),
            straightOwnerMethod(owner, 10, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0),
            memberResumeMethod(owner, thunkAnchored, 1, "arm0", "arm1", 3)),
        List.of(memberThunk, thunkAnchored), base.layouts(), List.of(base.fn()));
  }

  private static FinishedModuleReplay.FinishedMethod entryWithThunkAllocation(
      FinishedModuleReplay.Binding owner, int thunkLabel) {
    String name = "b8";
    String ready = "b8ready";
    FinishedModuleReplay.MethodInfo info = new FinishedModuleReplay.MethodInfo(8,
        FinishedModuleReplay.InfoKind.FUNCTION, name, 1, 0, 1, 0, 0, false);
    return finishedMethod(owner, name, 5, info, List.of(
        new FinishedModuleReplay.LabelOp(name),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber", "reserve",
            "(II)Z"),
        new FinishedModuleReplay.IfNeOp(ready),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserveFailed", "()I"),
        new FinishedModuleReplay.IReturnOp(),
        new FinishedModuleReplay.LabelOp(ready),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Fiber", "w", "[J"),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.InvokeOp("invokestatic", "ghcjvm.rts.HeapClosureOps",
            "captureWords", "([JI)[J"),
        new FinishedModuleReplay.StoreOp("astore", 2),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Fiber", "r",
            "[Ljava/lang/Object;"),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.InvokeOp("invokestatic", "ghcjvm.rts.HeapClosureOps",
            "captureRefs", "([Ljava/lang/Object;I)[Ljava/lang/Object;"),
        new FinishedModuleReplay.StoreOp("astore", 3),
        new FinishedModuleReplay.NewOp("ghcjvm.rts.Thunk"),
        new FinishedModuleReplay.DupOp(),
        new FinishedModuleReplay.LoadOp("aload", 0),
        new FinishedModuleReplay.FieldOp("getfield", "hs/main/Main", "infos",
            "[Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.LdcIntOp(thunkLabel),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.LoadOp("aload", 2),
        new FinishedModuleReplay.LoadOp("aload", 3),
        new FinishedModuleReplay.InvokeOp("invokespecial", "ghcjvm.rts.Thunk", "<init>",
            "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"),
        new FinishedModuleReplay.StoreOp("astore", 4),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.IReturnOp()));
  }
}
