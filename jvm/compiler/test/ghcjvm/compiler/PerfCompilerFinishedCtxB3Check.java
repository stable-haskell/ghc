// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.finished.CapturedThunkInfoContext;
import ghcjvm.compiler.finished.ConstructorLayoutContext;
import ghcjvm.compiler.finished.FinishedModuleReplay;
import ghcjvm.compiler.finished.MainGroupInfoContext;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 finished-context parity check (`perf-parity-100pct` lane
 * `perf-compiler-finished-ctx-b3`): single-pass indexes, presized
 * collections, hoisted key constants, and linearized scans across the
 * finished-context validation lane (constructor layouts, captured-thunk
 * rows, main-group rows, and their envelope parsers).
 *
 * <p>Zero behavior change by construction: every leg pins the exact
 * parse result, refusal message, or bank count the pre-optimization code
 * produced. Run in every JVM mode (the triad runs default,
 * {@code -Xint -Xverify:all}, {@code TieredStopAtLevel=1}, compact
 * headers):
 *
 * <pre>
 * java -cp ... ghcjvm.compiler.PerfCompilerFinishedCtxB3Check
 * </pre>
 */
final class PerfCompilerFinishedCtxB3Check {
  private PerfCompilerFinishedCtxB3Check() {}

  private static int checks;

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] argv) {
    bankLegs();
    capturedParseLegs();
    mainGroupParseLegs();
    negativeLegs();
    regressionLegs();
    System.out.println("ok perf-compiler-finished-ctx-b3-triad (" + checks + " checks)");
  }

  private static FinishedModuleReplay.Binding valueBinding() {
    return new FinishedModuleReplay.Binding("binding", "u", "M", "f", "v", null, null);
  }

  private static FinishedModuleReplay.Binding ctorBinding() {
    return new FinishedModuleReplay.Binding("constructor", "u", "M", "C", "d", null, null);
  }

  private static Map<String, Object> ownerMap(FinishedModuleReplay.Binding binding) {
    Map<String, Object> owner = new LinkedHashMap<>();
    owner.put("entity", binding.entity());
    owner.put("unit", binding.unit());
    owner.put("module", binding.module());
    owner.put("name", binding.name());
    owner.put("ns", binding.ns());
    if (binding.ord() != null) {
      owner.put("ord", binding.ord());
    }
    if (binding.parent() != null) {
      owner.put("parent", binding.parent());
    }
    return owner;
  }

  private static Map<String, Object> capturedRow(FinishedModuleReplay.Binding owner, int label) {
    Map<String, Object> row = new LinkedHashMap<>();
    row.put("owner", ownerMap(owner));
    row.put("label", Integer.valueOf(label));
    return row;
  }

  private static Map<String, Object> mainGroupRow(
      FinishedModuleReplay.Binding owner, List<Integer> labels, List<Integer> sats) {
    Map<String, Object> row = new LinkedHashMap<>();
    row.put("owner", ownerMap(owner));
    List<Object> rawLabels = new ArrayList<>();
    for (int label : labels) {
      rawLabels.add(Integer.valueOf(label));
    }
    row.put("labels", rawLabels);
    if (sats != null) {
      List<Object> rawSats = new ArrayList<>();
      for (int sat : sats) {
        rawSats.add(Integer.valueOf(sat));
      }
      row.put("sat_labels", rawSats);
    }
    return row;
  }

  private static void bankLegs() {
    ConstructorLayoutContext layout = new ConstructorLayoutContext(
        ctorBinding(), 0, List.of("int", "lifted", "int"));
    int[] banks = layout.bankCounts();
    check("b3-pos-bank-counts", banks[0] == 2 && banks[1] == 1,
        banks[0] + "/" + banks[1]);
    check("b3-pos-bank-words-refs",
        layout.wordFields() == 2 && layout.referenceFields() == 1
            && banks[0] == layout.wordFields() && banks[1] == layout.referenceFields(),
        layout.wordFields() + "/" + layout.referenceFields());
    ConstructorLayoutContext empty =
        new ConstructorLayoutContext(ctorBinding(), 1, List.of());
    int[] emptyBanks = empty.bankCounts();
    boolean emptyOk = emptyBanks[0] == 0 && emptyBanks[1] == 0;
    try {
      empty.requireArrayRepresentable();
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      emptyOk = false;
    }
    check("b3-pos-bank-empty", emptyOk, emptyBanks[0] + "/" + emptyBanks[1]);
    ConstructorLayoutContext mixed = new ConstructorLayoutContext(
        ctorBinding(), 2, List.of("int", "lifted", "int", "lifted"));
    boolean mixedOk = true;
    try {
      mixed.requireArrayRepresentable();
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      mixedOk = false;
    }
    int[] mixedBanks = mixed.bankCounts();
    check("b3-pos-bank-require-ok",
        mixedOk && mixedBanks[0] == 2 && mixedBanks[1] == 2, mixedOk);
  }

  private static void capturedParseLegs() {
    List<Object> rows = new ArrayList<>();
    rows.add(capturedRow(valueBinding(), 3));
    List<CapturedThunkInfoContext> parsed = CapturedThunkInfoContext.parse(rows);
    check("b3-pos-captured-parse",
        parsed.size() == 1 && parsed.get(0).owner().equals(valueBinding())
            && parsed.get(0).label() == 3,
        parsed);
    FinishedModuleReplay.Binding ordBinding = new FinishedModuleReplay.Binding(
        "binding", "u", "M", "g", "v", Integer.valueOf(2), "p");
    List<Object> ordRows = new ArrayList<>();
    ordRows.add(capturedRow(ordBinding, 4));
    List<CapturedThunkInfoContext> ordParsed = CapturedThunkInfoContext.parse(ordRows);
    check("b3-pos-captured-ord-parent",
        ordParsed.size() == 1 && ordParsed.get(0).owner().equals(ordBinding)
            && ordParsed.get(0).label() == 4,
        ordParsed);
  }

  private static void mainGroupParseLegs() {
    List<Object> rows = new ArrayList<>();
    rows.add(mainGroupRow(valueBinding(), List.of(5, 7), List.of(7)));
    List<MainGroupInfoContext> parsed = MainGroupInfoContext.parse(rows);
    check("b3-pos-maingroup-parse",
        parsed.size() == 1 && parsed.get(0).owner().equals(valueBinding())
            && parsed.get(0).labels().equals(List.of(5, 7))
            && parsed.get(0).satLabels().equals(List.of(7)),
        parsed);
    List<Object> plainRows = new ArrayList<>();
    plainRows.add(mainGroupRow(valueBinding(), List.of(5, 7), null));
    List<MainGroupInfoContext> plain = MainGroupInfoContext.parse(plainRows);
    check("b3-pos-maingroup-nosat",
        plain.size() == 1 && plain.get(0).satLabels().isEmpty()
            && plain.get(0).labels().equals(List.of(5, 7)),
        plain);
    FinishedModuleReplay.Binding other = new FinishedModuleReplay.Binding(
        "binding", "u", "M", "g", "v", null, null);
    List<Object> multi = new ArrayList<>();
    multi.add(mainGroupRow(valueBinding(), List.of(5, 7), List.of(7)));
    multi.add(mainGroupRow(other, List.of(9), null));
    List<MainGroupInfoContext> multiParsed = MainGroupInfoContext.parse(multi);
    check("b3-pos-maingroup-multi",
        multiParsed.size() == 2 && multiParsed.get(0).owner().equals(valueBinding())
            && multiParsed.get(1).owner().equals(other),
        multiParsed.size());
  }

  private static void expectRefused(String name, Runnable parse, String reason) {
    try {
      parse.run();
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      check(name, ("finished-method refused: " + reason).equals(refused.getMessage()),
          refused.getMessage());
      return;
    }
    check(name, false, "no refusal");
  }

  private static void negativeLegs() {
    expectRefused("b3-neg-captured-empty",
        () -> CapturedThunkInfoContext.parse(new ArrayList<>()),
        "envelope.captured_thunk_infos must be omitted when empty");
    Map<String, Object> missing = new LinkedHashMap<>();
    missing.put("owner", ownerMap(valueBinding()));
    List<Object> missingRows = new ArrayList<>();
    missingRows.add(missing);
    expectRefused("b3-neg-captured-missing-key",
        () -> CapturedThunkInfoContext.parse(missingRows),
        "envelope.captured_thunk_infos[0] is missing \"label\"");
    List<Object> dupRows = new ArrayList<>();
    dupRows.add(capturedRow(valueBinding(), 3));
    dupRows.add(capturedRow(valueBinding(), 3));
    expectRefused("b3-neg-captured-duplicate",
        () -> CapturedThunkInfoContext.parse(dupRows),
        "envelope.captured_thunk_infos[1] duplicates a captured-thunk (owner, label) pair");
    List<Object> negRows = new ArrayList<>();
    negRows.add(capturedRow(valueBinding(), -1));
    expectRefused("b3-neg-captured-negative",
        () -> CapturedThunkInfoContext.parse(negRows),
        "envelope.captured_thunk_infos[0].label is negative");
    FinishedModuleReplay.Binding funBinding = new FinishedModuleReplay.Binding(
        "function", "u", "M", "f", "v", null, null);
    List<Object> funRows = new ArrayList<>();
    funRows.add(capturedRow(funBinding, 3));
    expectRefused("b3-neg-captured-bad-owner",
        () -> CapturedThunkInfoContext.parse(funRows),
        "captured-thunk owner is not a full public value-binding identity");
    expectRefused("b3-neg-maingroup-empty",
        () -> MainGroupInfoContext.parse(new ArrayList<>()),
        "envelope.main_group_infos must be omitted when empty");
    List<Object> dupOwner = new ArrayList<>();
    dupOwner.add(mainGroupRow(valueBinding(), List.of(5, 7), null));
    dupOwner.add(mainGroupRow(valueBinding(), List.of(9), null));
    expectRefused("b3-neg-maingroup-dup-owner",
        () -> MainGroupInfoContext.parse(dupOwner),
        "envelope.main_group_infos[1] duplicates a main-group owner");
    List<Object> foreignSat = new ArrayList<>();
    foreignSat.add(mainGroupRow(valueBinding(), List.of(5, 7), List.of(9)));
    expectRefused("b3-neg-maingroup-sat-foreign",
        () -> MainGroupInfoContext.parse(foreignSat),
        "envelope.main_group_infos[0].sat_labels[0] is not a group label");
    List<Object> entrySat = new ArrayList<>();
    entrySat.add(mainGroupRow(valueBinding(), List.of(5, 7), List.of(5)));
    expectRefused("b3-neg-maingroup-sat-entry",
        () -> MainGroupInfoContext.parse(entrySat),
        "envelope.main_group_infos[0].sat_labels names the entry label");
    List<Object> dupSat = new ArrayList<>();
    dupSat.add(mainGroupRow(valueBinding(), List.of(5, 7), List.of(7, 7)));
    expectRefused("b3-neg-maingroup-sat-dup",
        () -> MainGroupInfoContext.parse(dupSat),
        "envelope.main_group_infos[0] duplicates a main-group sat label");
    ConstructorLayoutContext foreign = new ConstructorLayoutContext(
        ctorBinding(), 0, List.of("addr"));
    expectRefused("b3-neg-layout-bank", foreign::requireArrayRepresentable,
        "constructor layout exceeds the lexical array representation or bank bounds");
    List<String> wide = new ArrayList<>();
    for (int i = 0; i < 65; i++) {
      wide.add("int");
    }
    ConstructorLayoutContext over = new ConstructorLayoutContext(ctorBinding(), 0, wide);
    expectRefused("b3-neg-layout-bound", over::requireArrayRepresentable,
        "constructor layout exceeds the lexical array representation or bank bounds");
    try {
      new ConstructorLayoutContext(
          new FinishedModuleReplay.Binding(
              "function", "u", "M", "C", "d", null, null), 0, List.of("int"));
      check("b3-neg-layout-identity", false, "no refusal");
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      check("b3-neg-layout-identity",
          "finished-method refused: constructor layout has an invalid identity, tag, or field representation"
              .equals(refused.getMessage()),
          refused.getMessage());
    }
  }

  private static void regressionLegs() {
    List<Object> rows = new ArrayList<>();
    rows.add(capturedRow(valueBinding(), 3));
    check("b3-reg-captured-twice",
        CapturedThunkInfoContext.parse(rows).equals(CapturedThunkInfoContext.parse(rows)),
        "stable");
    List<Object> groups = new ArrayList<>();
    groups.add(mainGroupRow(valueBinding(), List.of(5, 7), List.of(7)));
    check("b3-reg-maingroup-twice",
        MainGroupInfoContext.parse(groups).equals(MainGroupInfoContext.parse(groups)),
        "stable");
    List<List<String>> tables = List.of(
        List.of(), List.of("int"), List.of("lifted"),
        List.of("int", "lifted", "int", "lifted", "int"));
    boolean stable = true;
    for (List<String> fields : tables) {
      ConstructorLayoutContext layout = new ConstructorLayoutContext(ctorBinding(), 0, fields);
      int[] banks = layout.bankCounts();
      int[] again = layout.bankCounts();
      stable = stable && banks[0] == again[0] && banks[1] == again[1]
          && banks[0] == layout.wordFields() && banks[1] == layout.referenceFields();
    }
    check("b3-reg-bank-matches-wordfields", stable, "bank census");
  }
}
