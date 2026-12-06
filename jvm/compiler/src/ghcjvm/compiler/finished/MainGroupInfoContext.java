// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** Source-proven Main-group routing for one Main-placed binding. */
public record MainGroupInfoContext(
    FinishedModuleReplay.Binding owner,
    List<Integer> labels,
    List<Integer> satLabels) {

  /** Existing callers without source-proven sat-action labels. */
  public MainGroupInfoContext(
      FinishedModuleReplay.Binding owner,
      List<Integer> labels) {
    this(owner, labels, List.of());
  }

  public MainGroupInfoContext {
    Objects.requireNonNull(owner, "mainGroupInfo.owner");
    Objects.requireNonNull(labels, "mainGroupInfo.labels");
    Objects.requireNonNull(satLabels, "mainGroupInfo.satLabels");
    if (!owner.entity().equals("binding") || !owner.ns().equals("v")
        || owner.unit().isBlank() || owner.module().isBlank() || owner.name().isBlank()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "main-group owner is not a full public value-binding identity");
    }
    if (labels.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "main-group labels is empty");
    }
    for (int label : labels) {
      if (label < 0) {
        throw new FinishedModuleReplay.FinishedRefused(
            "main-group label is negative: " + label);
      }
    }
    labels = List.copyOf(labels);
    satLabels = List.copyOf(satLabels);
    Set<Integer> seenSat = new LinkedHashSet<>();
    for (int sat : satLabels) {
      if (sat < 0) {
        throw new FinishedModuleReplay.FinishedRefused(
            "main-group sat label is negative: " + sat);
      }
      if (!seenSat.add(sat)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "main-group sat labels duplicate: " + sat);
      }
    }
    for (int sat : satLabels) {
      if (!labels.contains(sat)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "main-group sat label is not a group label: " + sat);
      }
    }
    if (!satLabels.isEmpty() && satLabels.contains(labels.get(0))) {
      throw new FinishedModuleReplay.FinishedRefused(
          "main-group sat labels contain the entry label");
    }
  }

  /**
   * Exact key sets for the main-group row parser. The old code
   * allocated these lists per row for a read-only membership test;
   * the constants below answer the same test with no per-row
   * allocation.
   */
  private static final List<String> ROW_REQUIRED = List.of("owner", "labels");
  private static final List<String> ROW_ALLOWED = List.of("owner", "labels", "sat_labels");

  /** Strict parser for the optional nonempty envelope array. */
  public static List<MainGroupInfoContext> parse(Object value) {
    List<Object> rows =
        ModuleEnvelopeMain.EnvelopeJson.arr(value, "envelope.main_group_infos");
    if (rows.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope.main_group_infos must be omitted when empty");
    }
    List<MainGroupInfoContext> contexts = new ArrayList<>(rows.size());
    Set<FinishedModuleReplay.Binding> seenOwners = new LinkedHashSet<>(rows.size() * 2 + 1);
    for (int i = 0; i < rows.size(); i++) {
      String where = "envelope.main_group_infos[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), where);
      ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, ROW_REQUIRED, where, ROW_ALLOWED);
      FinishedModuleReplay.Binding owner =
          LexicalInfoContext.parseBindingIdentity(row.get("owner"), where + ".owner");
      if (!seenOwners.add(owner)) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " duplicates a main-group owner");
      }
      List<Object> rawLabels =
          ModuleEnvelopeMain.EnvelopeJson.arr(row.get("labels"), where + ".labels");
      List<Integer> labels = new ArrayList<>(rawLabels.size());
      Set<Integer> seen = new LinkedHashSet<>(rawLabels.size() * 2 + 1);
      for (int n = 0; n < rawLabels.size(); n++) {
        int label =
            ModuleEnvelopeMain.EnvelopeJson.num(rawLabels.get(n), where + ".labels[" + n + "]");
        if (label < 0) {
          throw new FinishedModuleReplay.FinishedRefused(where + ".labels[" + n + "] is negative");
        }
        if (!seen.add(label)) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " duplicates a main-group label");
        }
        labels.add(label);
      }
      if (labels.isEmpty()) {
        throw new FinishedModuleReplay.FinishedRefused(where + ".labels is empty");
      }
      List<Integer> satLabels = List.of();
      if (row.containsKey("sat_labels")) {
        List<Object> rawSat =
            ModuleEnvelopeMain.EnvelopeJson.arr(row.get("sat_labels"), where + ".sat_labels");
        if (rawSat.isEmpty()) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + ".sat_labels must be omitted when empty");
        }
        List<Integer> sats = new ArrayList<>(rawSat.size());
        Set<Integer> seenSat = new LinkedHashSet<>(rawSat.size() * 2 + 1);
        for (int n = 0; n < rawSat.size(); n++) {
          int sat = ModuleEnvelopeMain.EnvelopeJson.num(
              rawSat.get(n), where + ".sat_labels[" + n + "]");
          if (sat < 0) {
            throw new FinishedModuleReplay.FinishedRefused(
                where + ".sat_labels[" + n + "] is negative");
          }
          if (!seenSat.add(sat)) {
            throw new FinishedModuleReplay.FinishedRefused(
                where + " duplicates a main-group sat label");
          }
          sats.add(sat);
        }
        // Note [Single-pass membership]: the old code ran a linear
        // `labels.contains` per sat label plus a linear scan for the
        // entry label. One set below answers both with the same
        // outcomes.
        Set<Integer> labelSet = new LinkedHashSet<>(labels);
        for (int n = 0; n < sats.size(); n++) {
          if (!labelSet.contains(sats.get(n))) {
            throw new FinishedModuleReplay.FinishedRefused(
                where + ".sat_labels[" + n + "] is not a group label");
          }
        }
        // `seenSat` holds exactly the sat labels, so this is the old
        // `sats.contains(labels.get(0))` test with no linear scan.
        if (seenSat.contains(labels.get(0))) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + ".sat_labels names the entry label");
        }
        satLabels = List.copyOf(sats);
      }
      contexts.add(new MainGroupInfoContext(owner, labels, satLabels));
    }
    return List.copyOf(contexts);
  }
}
