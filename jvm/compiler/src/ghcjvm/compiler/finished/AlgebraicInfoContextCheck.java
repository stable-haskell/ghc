// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.nio.file.Files;
import java.nio.file.Path;

/** Focused strict-wire and placement controls for algebraic info contexts. */
public final class AlgebraicInfoContextCheck {
  private AlgebraicInfoContextCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) throw new AssertionError("FAIL " + name);
  }

  private static void refuse(String name, Object wire) {
    boolean refused = false;
    try {
      AlgebraicInfoContext.parse(wire);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static Map<String, Object> owner(String name) {
    return Map.of("entity", "binding", "unit", "main", "module", "Main",
        "name", name, "ns", "v", "ord", 0);
  }

  private static Map<String, Object> local(String name, int ordinal) {
    return Map.of("entity", "binding", "name", name, "ns", "v", "ord", ordinal);
  }

  private static Map<String, Object> capture(String name, int ordinal) {
    return Map.of("id", local(name, ordinal), "rep", "lifted");
  }

  private static Map<String, Object> step(String kind) {
    return Map.of("kind", kind);
  }

  private static Map<String, Object> alternative(int index) {
    return Map.of("kind", "case_alternative", "index", index);
  }

  private static Map<String, Object> resume(String ownerName, int label, int entry) {
    return Map.of("owner", owner(ownerName), "label", label, "info_index", label, "path", List.of(),
        "role", "resume", "entry_label", entry, "incoming", List.of("lifted"), "saved", List.of());
  }

  private static Map<String, Object> thunk(String ownerName, int label, List<Object> path, String local,
      List<Object> captures) {
    return Map.of("owner", owner(ownerName), "label", label, "info_index", label, "path", path,
        "role", "thunk", "local", local(local, 100 + label), "source_arity", 0,
        "captures", captures);
  }

  private static List<Object> validRows(String ownerName) {
    return List.of(
        resume(ownerName, 11, 10),
        thunk(ownerName, 12, List.of(alternative(1)), "max_sat", List.of(capture("dictionary", 1), capture("left", 2))),
        thunk(ownerName, 13, List.of(alternative(1), step("let_rhs")), "right_sat", List.of(capture("right", 3))),
        thunk(ownerName, 14, List.of(alternative(1), step("let_rhs"), step("let_tail")),
            "left_sat", List.of(capture("left", 2))));
  }

  private static FinishedModuleReplay.FinishedMethod method(
      FinishedModuleReplay.Binding owner, int label, FinishedModuleReplay.InfoKind kind,
      int formal, int incomingW, int incomingR, int savedW, int savedR) {
    FinishedModuleReplay.MethodInfo info = new FinishedModuleReplay.MethodInfo(label, kind,
        "b" + label, formal, incomingW, incomingR, savedW, savedR, incomingW > 0);
    return new FinishedModuleReplay.FinishedMethod(owner, "hs/main/Main", "b" + label,
        FinishedModuleReplay.DESCRIPTOR, "0".repeat(64), "1".repeat(64), 4,
        List.of(info), List.of(new FinishedModuleReplay.LabelOp("b" + label),
            new FinishedModuleReplay.IReturnOp()));
  }

  private static FinishedModuleReplay.FinishedMethod combinedOwnerMethod(
      FinishedModuleReplay.Binding owner, List<FinishedModuleReplay.MethodInfo> infos) {
    return new FinishedModuleReplay.FinishedMethod(owner, "hs/main/Main", "b2",
        FinishedModuleReplay.DESCRIPTOR, "0".repeat(64), "1".repeat(64), 4,
        infos, List.of(new FinishedModuleReplay.LabelOp("b2"),
            new FinishedModuleReplay.IReturnOp()));
  }

  public static void main(String[] args) {
    try {
      Path rowsPath = args.length == 0
          ? Path.of("tests/e2e/fixtures/upstream-cgrun007/algebraic-infos.json")
          : Path.of(args[0]);
      List<AlgebraicInfoContext> actual = AlgebraicInfoContext.parse(
          ModuleEnvelopeMain.EnvelopeJson.parse(Files.readString(rowsPath)));
      check("actual source projection binds dense labels after its public entry",
          actual.getFirst().role() instanceof AlgebraicInfoContext.Resume actualResume
              && actual.stream().allMatch(row -> row.owner().equals(actual.getFirst().owner()))
              && actual.stream().map(AlgebraicInfoContext::label).toList().equals(List.of(
                  actualResume.entryLabel() + 1, actualResume.entryLabel() + 2,
                  actualResume.entryLabel() + 3, actualResume.entryLabel() + 4))
              && actual.get(1).path().equals(List.of(new AlgebraicInfoContext.PathStep("case_alternative", 1))));
      FinishedModuleReplay.Binding actualOwner = actual.getFirst().owner();
      List<FinishedModuleReplay.MethodInfo> actualInfos = List.of(
          new FinishedModuleReplay.MethodInfo(2, FinishedModuleReplay.InfoKind.FUNCTION,
              "b2", 1, 0, 1, 0, 0, false),
          new FinishedModuleReplay.MethodInfo(3, FinishedModuleReplay.InfoKind.RETURN_POINT,
              "b3", 1, 0, 1, 0, 0, false),
          new FinishedModuleReplay.MethodInfo(4, FinishedModuleReplay.InfoKind.THUNK,
              "b4", 2, 0, 2, 0, 2, false),
          new FinishedModuleReplay.MethodInfo(5, FinishedModuleReplay.InfoKind.THUNK,
              "b5", 1, 0, 1, 0, 1, false),
          new FinishedModuleReplay.MethodInfo(6, FinishedModuleReplay.InfoKind.THUNK,
              "b6", 1, 0, 1, 0, 1, false));
      Map<FinishedModuleReplay.Binding, Integer> actualPublic =
          AlgebraicInfoContext.publicEntryIndices(actual,
              List.of(combinedOwnerMethod(actualOwner, actualInfos)));
      AlgebraicInfoContext.validatePlacement(actual, actualPublic);
      check("actual source placement admits the primary plus four owned infos",
          actualPublic.get(actualOwner) == 2);
    } catch (java.io.IOException e) {
      throw new AssertionError("could not read the pinned actual algebraic projection", e);
    }
    List<AlgebraicInfoContext> contexts = AlgebraicInfoContext.parse(validRows("height"));
    check("algebraic profile has one resume and three lifted local thunks",
        contexts.size() == 4 && contexts.get(0).role() instanceof AlgebraicInfoContext.Resume
            && contexts.stream().filter(row -> row.role() instanceof AlgebraicInfoContext.Thunk).count() == 3);
    FinishedModuleReplay.Binding binding = contexts.getFirst().owner();
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    methods.add(method(binding, 10, FinishedModuleReplay.InfoKind.FUNCTION, 1, 0, 1, 0, 0));
    methods.add(method(binding, 11, FinishedModuleReplay.InfoKind.RETURN_POINT, 1, 0, 1, 0, 0));
    methods.add(method(binding, 12, FinishedModuleReplay.InfoKind.THUNK, 2, 0, 2, 0, 2));
    methods.add(method(binding, 13, FinishedModuleReplay.InfoKind.THUNK, 1, 0, 1, 0, 1));
    methods.add(method(binding, 14, FinishedModuleReplay.InfoKind.THUNK, 1, 0, 1, 0, 1));
    Map<FinishedModuleReplay.Binding, Integer> entries =
        AlgebraicInfoContext.publicEntryIndices(contexts, methods);
    check("public entry resolves from its supplied Function method", entries.get(binding) == 10);
    AlgebraicInfoContext.validatePlacement(contexts, entries);
    AlgebraicFinishedChecks.verifyInfoContexts(methods, contexts);
    check("source rows and separate physical Info methods agree", true);
    List<AlgebraicInfoContext> renamed = AlgebraicInfoContext.parse(validRows("depth"));
    FinishedModuleReplay.Binding renamedBinding = renamed.getFirst().owner();
    check("renamed function owner differs by identity, not shape",
        !renamedBinding.equals(binding) && renamedBinding.name().equals("depth"));
    List<FinishedModuleReplay.FinishedMethod> renamedMethods = methods.stream().map(renamedMethod ->
        new FinishedModuleReplay.FinishedMethod(renamedBinding, renamedMethod.owner(),
            renamedMethod.name(), renamedMethod.descriptor(), renamedMethod.docHash(),
            renamedMethod.srcHash(), renamedMethod.maxLocals(), renamedMethod.infos(),
            renamedMethod.code())).toList();
    Map<FinishedModuleReplay.Binding, Integer> renamedEntries =
        AlgebraicInfoContext.publicEntryIndices(renamed, renamedMethods);
    check("renamed public entry resolves from its supplied Function method",
        renamedEntries.get(renamedBinding) == 10);
    AlgebraicInfoContext.validatePlacement(renamed, renamedEntries);
    AlgebraicFinishedChecks.verifyInfoContexts(renamedMethods, renamed);
    check("renamed source rows verify by identity, not spelling", true);
    List<AlgebraicInfoContext> validContextsForGeometry = contexts;
    List<FinishedModuleReplay.FinishedMethod> wrongGeometry = new ArrayList<>(methods);
    wrongGeometry.set(2, method(binding, 12, FinishedModuleReplay.InfoKind.THUNK,
        2, 0, 2, 0, 1));
    check("thunk Info with incomplete captured-ref saved geometry refuses",
        isRefused(() -> AlgebraicFinishedChecks.verifyInfoContexts(wrongGeometry, validContextsForGeometry)));

    Map<String, Object> extra = new LinkedHashMap<>(cast(validRows("height").get(1)));
    extra.put("untrusted", true);
    List<Object> bad = new ArrayList<>(validRows("height"));
    bad.set(1, extra);
    refuse("unknown row keys refuse", bad);
    refuse("empty algebraic profile refuses", List.of());

    bad = new ArrayList<>(validRows("height"));
    bad.set(2, thunk("height", 12, List.of(alternative(1), step("let_rhs")), "right_sat", List.of(capture("right", 3))));
    refuse("duplicate labels refuse", bad);
    bad = new ArrayList<>(validRows("height"));
    bad.set(3, thunk("height", 14, List.of(alternative(1), step("let_rhs"), step("let_tail")),
        "left_sat", List.of(Map.of("id", local("left", 2), "rep", "int"))));
    refuse("unsupported word capture refuses", bad);
    bad = new ArrayList<>(validRows("height"));
    bad.set(0, Map.of("owner", owner("height"), "label", 11, "info_index", 11, "path", List.of(),
        "role", "resume", "entry_label", 10, "incoming", List.of("int"), "saved", List.of()));
    refuse("resume with wrong incoming representation refuses", bad);
    bad = new ArrayList<>(validRows("height"));
    bad.set(0, Map.of("owner", owner("height"), "label", 11, "info_index", 11, "path", List.of(),
        "role", "resume", "entry_label", 10, "incoming", List.of("lifted"), "saved", List.of("lifted")));
    refuse("resume with saved values refuses", bad);
    bad = new ArrayList<>(validRows("height"));
    bad.set(1, thunk("height", 12, List.of(alternative(2)), "max_sat", List.of(capture("dictionary", 1), capture("left", 2))));
    refuse("case alternative index outside the frozen profile refuses", bad);
    bad = new ArrayList<>(validRows("height"));
    bad.set(0, resume("height", 11, 9));
    contexts = AlgebraicInfoContext.parse(bad);
    List<AlgebraicInfoContext> wrongParent = contexts;
    check("resume cannot claim a different parent entry", isRefused(() -> AlgebraicInfoContext.validatePlacement(wrongParent, entries)));
    bad = new ArrayList<>(validRows("height"));
    bad.remove(3);
    contexts = AlgebraicInfoContext.parse(bad);
    List<AlgebraicInfoContext> missing = contexts;
    check("incomplete source profile refuses", isRefused(() -> AlgebraicInfoContext.validatePlacement(missing, entries)));
    System.out.println("PASS " + checks + " algebraic info context checks");
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> cast(Object value) { return (Map<String, Object>) value; }

  private static boolean isRefused(Runnable check) {
    try {
      check.run();
      return false;
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      return true;
    }
  }
}
