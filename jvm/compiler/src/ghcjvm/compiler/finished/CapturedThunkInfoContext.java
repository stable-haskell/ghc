// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** Source-proven captured-THUNK provenance for one Main-placed coordinator decl. */
public record CapturedThunkInfoContext(
    FinishedModuleReplay.Binding owner,
    int label) {

  public CapturedThunkInfoContext {
    Objects.requireNonNull(owner, "capturedThunkInfo.owner");
    if (!owner.entity().equals("binding") || !owner.ns().equals("v")
        || owner.unit().isBlank() || owner.module().isBlank() || owner.name().isBlank()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "captured-thunk owner is not a full public value-binding identity");
    }
    if (label < 0) {
      throw new FinishedModuleReplay.FinishedRefused(
          "captured-thunk label is negative: " + label);
    }
  }

  /** Strict parser for the optional nonempty envelope array. */
  public static List<CapturedThunkInfoContext> parse(Object value) {
    List<Object> rows =
        ModuleEnvelopeMain.EnvelopeJson.arr(value, "envelope.captured_thunk_infos");
    if (rows.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope.captured_thunk_infos must be omitted when empty");
    }
    List<CapturedThunkInfoContext> contexts = new ArrayList<>(rows.size());
    Set<OwnerLabel> seen = new LinkedHashSet<>();
    for (int i = 0; i < rows.size(); i++) {
      String where = "envelope.captured_thunk_infos[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), where);
      ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, List.of("owner", "label"), where);
      FinishedModuleReplay.Binding owner =
          LexicalInfoContext.parseBindingIdentity(row.get("owner"), where + ".owner");
      int label = ModuleEnvelopeMain.EnvelopeJson.num(row.get("label"), where + ".label");
      if (label < 0) {
        throw new FinishedModuleReplay.FinishedRefused(where + ".label is negative");
      }
      CapturedThunkInfoContext context = new CapturedThunkInfoContext(owner, label);
      if (!seen.add(new OwnerLabel(owner, label))) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " duplicates a captured-thunk (owner, label) pair");
      }
      contexts.add(context);
    }
    return List.copyOf(contexts);
  }

  /** One declared captured pair, for duplicate detection. */
  private record OwnerLabel(FinishedModuleReplay.Binding owner, int label) {}
}
